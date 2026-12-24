#include <libasr/codegen/llvm_execution_scopes.h>

#include <map>

#include <llvm/ADT/SmallVector.h>
#include <llvm/IR/InstIterator.h>
#include <llvm/IR/InstrTypes.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/LLVMContext.h>
#if LLVM_VERSION_MAJOR >= 17
#include <llvm/ADT/GraphTraits.h>
#include <llvm/ADT/SCCIterator.h>
#include <llvm/Analysis/CGSCCPassManager.h>
#include <llvm/Analysis/LazyCallGraph.h>
#include <llvm/IR/PassManager.h>
#endif

#if LLVM_VERSION_MAJOR >= 17
namespace {

// A function, or all functions of one type whose address is taken
struct CallNode {
    llvm::Function *function = nullptr;
    llvm::SmallVector<CallNode *, 4> callees;
};

} // namespace

template <>
struct llvm::GraphTraits<CallNode *> {
    using NodeRef = CallNode *;
    using ChildIteratorType = llvm::SmallVectorImpl<CallNode *>::iterator;
    static NodeRef getEntryNode(CallNode *node) { return node; }
    static ChildIteratorType child_begin(NodeRef node) { return node->callees.begin(); }
    static ChildIteratorType child_end(NodeRef node) { return node->callees.end(); }
};
#endif

namespace LCompilers {

namespace {

const char *const guard_name = "lcompilers.execution_scope_guard";
// "": before the function simplification pipeline, "active", or "inactive"
const char *const state_name = "lcompilers-execution-scopes";

const llvm::Metadata *get_domain(const llvm::MDNode &scope) {
    return scope.getNumOperands() > 1 ? scope.getOperand(1).get() : nullptr;
}

// Adds the guard to the !alias.scope lists of `f` with a scope of its domain,
// or removes it from them.
void update_guard(llvm::Function &f, bool add) {
    llvm::MDNode *guard = f.getMetadata(guard_name);
    if (!guard) {
        return;
    }
    const llvm::Metadata *domain = get_domain(*guard);
    for (llvm::Instruction &i : llvm::instructions(f)) {
        const llvm::MDNode *list = i.getMetadata(llvm::LLVMContext::MD_alias_scope);
        if (!list) {
            continue;
        }
        llvm::SmallVector<llvm::Metadata *, 4> scopes;
        bool has_execution_scope = false;
        for (const llvm::MDOperand &operand : list->operands()) {
            auto *scope = llvm::dyn_cast<llvm::MDNode>(operand.get());
            if (scope == guard) {
                continue;
            }
            has_execution_scope |= scope && get_domain(*scope) == domain;
            scopes.push_back(operand.get());
        }
        if (add && has_execution_scope) {
            scopes.push_back(guard);
        }
        i.setMetadata(llvm::LLVMContext::MD_alias_scope,
            llvm::MDNode::get(f.getContext(), scopes));
    }
}

} // namespace

void set_execution_scope_guard(llvm::Function &f, llvm::MDNode *guard) {
    f.setMetadata(guard_name, guard);
}

void activate_execution_scopes(llvm::Function &f) {
    update_guard(f, false);
    f.addFnAttr(state_name, "active");
}

void deactivate_execution_scopes(llvm::Function &f) {
    update_guard(f, true);
    f.addFnAttr(state_name, "inactive");
}

#if LLVM_VERSION_MAJOR >= 17
namespace {

llvm::StringRef get_state(const llvm::Function &f) {
    return f.getFnAttribute(state_name).getValueAsString();
}

// The functions of `m` that may call themselves, directly or through others.
// An edge of `graph` is a call or any other reference, also through global
// variables such as the tables of type-bound procedures. An indirect call, of
// a dummy procedure for example, may call any function of its type whose
// address is taken. LLVM could also turn a call with another type into a direct
// one and inline it, but the types only differ if the interfaces do, which is
// not valid Fortran.
llvm::SmallVector<llvm::Function *, 16> get_recursive_functions(llvm::Module &m,
        llvm::LazyCallGraph &graph) {
    std::map<const llvm::Function *, CallNode> functions;
    // The callees of the indirect calls of each type
    std::map<const llvm::FunctionType *, CallNode> indirect_callees;
    CallNode root;
    graph.buildRefSCCs();
    for (llvm::Function &f : m) {
        if (f.isDeclaration()) {
            continue;
        }
        CallNode &node = functions[&f];
        node.function = &f;
        root.callees.push_back(&node);
        if (llvm::LazyCallGraph::Node *references = graph.lookup(f)) {
            for (llvm::LazyCallGraph::Edge &edge : **references) {
                node.callees.push_back(&functions[&edge.getFunction()]);
            }
        }
        for (llvm::Instruction &i : llvm::instructions(f)) {
            auto *call = llvm::dyn_cast<llvm::CallBase>(&i);
            if (call && !call->isInlineAsm() && !call->getCalledFunction()) {
                node.callees.push_back(&indirect_callees[call->getFunctionType()]);
            }
        }
        if (f.hasAddressTaken()) {
            indirect_callees[f.getFunctionType()].callees.push_back(&node);
        }
    }
    llvm::SmallVector<llvm::Function *, 16> recursive;
    for (auto cycle = llvm::scc_begin(&root); !cycle.isAtEnd(); ++cycle) {
        if (!cycle.hasCycle()) {
            continue;
        }
        for (const CallNode *node : *cycle) {
            if (node->function) {
                recursive.push_back(node->function);
            }
        }
    }
    return recursive;
}

// Runs before anything is inlined, also if the module was optimized before.
// Adds the guards again, and makes them permanent in the procedures that may
// call themselves. The latter must happen before other passes remove the calls.
struct ResetPass : public llvm::PassInfoMixin<ResetPass> {
    llvm::PreservedAnalyses run(llvm::Module &m, llvm::ModuleAnalysisManager &am) {
        bool has_guard = false;
        for (llvm::Function &f : m) {
            if (get_state(f) == "active") {
                deactivate_execution_scopes(f);
            }
            f.removeFnAttr(state_name);
            has_guard |= f.getMetadata(guard_name) != nullptr;
        }
        if (!has_guard) {
            return llvm::PreservedAnalyses::all();
        }
        for (llvm::Function *f : get_recursive_functions(m,
                am.getResult<llvm::LazyCallGraphAnalysis>(m))) {
            f->setMetadata(guard_name, nullptr);
        }
        // The passes that follow change the calls
        llvm::PreservedAnalyses preserved = llvm::PreservedAnalyses::all();
        preserved.abandon<llvm::LazyCallGraphAnalysis>();
        return preserved;
    }
    static bool isRequired() { return true; }
};

// Runs after each instance of the instruction combiner, but only has an effect
// after the first one of the function simplification pipeline: there are others
// before the inliner runs and after DeactivatePass.
struct ActivateForSimplificationPass
        : public llvm::PassInfoMixin<ActivateForSimplificationPass> {
    llvm::PreservedAnalyses run(llvm::Function &f, llvm::FunctionAnalysisManager &am) {
        const auto &module_analyses
            = am.getResult<llvm::ModuleAnalysisManagerFunctionProxy>(f);
        // The proxy exists once the pass manager that inlines has started
        if (f.getMetadata(guard_name) && get_state(f).empty()
                && module_analyses.cachedResultExists<
                    llvm::CGSCCAnalysisManagerModuleProxy>(*f.getParent())) {
            activate_execution_scopes(f);
        }
        return llvm::PreservedAnalyses::all();
    }
};

struct DeactivatePass : public llvm::PassInfoMixin<DeactivatePass> {
    llvm::PreservedAnalyses run(llvm::Function &f, llvm::FunctionAnalysisManager &) {
        if (get_state(f) == "active") {
            deactivate_execution_scopes(f);
        }
        return llvm::PreservedAnalyses::all();
    }
    static bool isRequired() { return true; }
};

struct ActivatePass : public llvm::PassInfoMixin<ActivatePass> {
    llvm::PreservedAnalyses run(llvm::Function &f, llvm::FunctionAnalysisManager &) {
        if (f.getMetadata(guard_name)) {
            activate_execution_scopes(f);
        }
        return llvm::PreservedAnalyses::all();
    }
};

} // namespace

void register_execution_scope_passes(llvm::PassBuilder &pb) {
    pb.registerPipelineStartEPCallback([](llvm::ModulePassManager &mpm,
            llvm::OptimizationLevel) {
        mpm.addPass(ResetPass());
    });
    pb.registerPeepholeEPCallback([](llvm::FunctionPassManager &fpm,
            llvm::OptimizationLevel level) {
        // The function simplification pipeline of O1 may lack the extension
        // point that DeactivatePass needs
        if (level != llvm::OptimizationLevel::O1) {
            fpm.addPass(ActivateForSimplificationPass());
        }
    });
    pb.registerScalarOptimizerLateEPCallback([](llvm::FunctionPassManager &fpm,
            llvm::OptimizationLevel) {
        fpm.addPass(DeactivatePass());
    });
    pb.registerOptimizerEarlyEPCallback([](llvm::ModulePassManager &mpm, auto...) {
        mpm.addPass(llvm::createModuleToFunctionPassAdaptor(ActivatePass()));
    });
}
#endif

} // namespace LCompilers
