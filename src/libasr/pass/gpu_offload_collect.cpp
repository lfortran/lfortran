#include <deque>

#include <libasr/asr_utils.h>
#include <libasr/codegen/gpu_utils.h>
#include <libasr/pass/gpu_data_layout.h>
#include <libasr/pass/gpu_offload_collect.h>
#include <libasr/pass/gpu_offload_rewrite.h>

namespace LCompilers {

bool expr_has_function_call(ASR::expr_t *expr) {
    if (!expr) return false;
    ContainsFunctionCall checker;
    checker.visit_expr(*expr);
    return checker.found;
}

bool gpu_is_array_function_result(ASR::expr_t *e) {
    if (!e) return false;
    e = ASRUtils::get_past_array_physical_cast(e);
    if (!ASR::is_a<ASR::FunctionCall_t>(*e)) return false;
    ASR::FunctionCall_t *fc = ASR::down_cast<ASR::FunctionCall_t>(e);
    if (ASRUtils::is_elemental(fc->m_name)) return false;
    if (!ASRUtils::is_array(fc->m_type)) return false;
    ASR::ttype_t *elem = ASRUtils::extract_type(fc->m_type);
    return ASR::is_a<ASR::Integer_t>(*elem) || ASR::is_a<ASR::Real_t>(*elem)
        || ASR::is_a<ASR::Complex_t>(*elem)
        || ASR::is_a<ASR::Logical_t>(*elem)
        || ASR::is_a<ASR::StructType_t>(*elem);
}

void gpu_check_host_expr_index_free(ASR::expr_t *host_expr,
        const std::set<std::string> &index_names, const std::string &what) {
    if (!host_expr || index_names.empty()) return;
    GpuVarNameCollector c;
    c.visit_expr(*host_expr);
    for (const std::string &n : c.names) {
        if (index_names.count(n)) {
            throw LCompilersException(
                "GPU offload: the host expression for " + what +
                " refers to the loop index '" + n + "', which has no "
                "value outside the loop");
        }
    }
}

bool is_single_assignment_binding(ASR::symbol_t *sym,
        ASR::stmt_t **body, size_t n_body) {
    AssignmentTargetCounter counter(sym);
    for (size_t i = 0; i < n_body; i++) {
        counter.visit_stmt(*body[i]);
    }
    return counter.count == 1;
}

std::vector<ASR::Function_t*> reachable_routines(ASR::stmt_t **body,
        size_t n_body, GpuProcedureImplementations &implementations) {
    std::vector<ASR::Function_t*> order;
    std::set<ASR::Function_t*> seen;
    std::deque<ASR::Function_t*> work;
    auto reach = [&](ASR::Function_t *fn) {
        fn = implementations.implementation(fn);
        if (seen.insert(fn).second) work.push_back(fn);
    };
    // A routine handed over as an actual argument is reached too: whoever
    // receives it calls it.
    for (ASR::Function_t *fn : gpu_callees(body, n_body, true)) reach(fn);
    while (!work.empty()) {
        ASR::Function_t *fn = work.front();
        work.pop_front();
        order.push_back(fn);
        for (ASR::Function_t *callee : gpu_callees(fn->m_body,
                fn->n_body, true)) {
            reach(callee);
        }
    }
    return order;
}

ASR::expr_t* gpu_liveout_slot(Allocator &al, const Location &loc,
        ASR::symbol_t *buffer, ASR::ttype_t *scalar_type) {
    ASR::array_index_t index;
    index.loc = loc;
    index.m_left = nullptr;
    index.m_right = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 1,
        ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)),
        ASR::integerbozType::Decimal));
    index.m_step = nullptr;
    Vec<ASR::array_index_t> indices;
    indices.reserve(al, 1);
    indices.push_back(al, index);
    return ASRUtils::EXPR(ASR::make_ArrayItem_t(al, loc,
        ASRUtils::EXPR(ASR::make_Var_t(al, loc, buffer)), indices.p, 1,
        ASRUtils::duplicate_type(al, scalar_type),
        ASR::arraystorageType::ColMajor, nullptr, false));
}

namespace {

// Where the base of a designator is: the operand a component, an element,
// a section, a part of a complex number or a substring is taken from.
ASR::expr_t **gpu_designator_base_slot(ASR::expr_t *e) {
    if (ASR::is_a<ASR::StructInstanceMember_t>(*e)) {
        return &ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_v;
    } else if (ASR::is_a<ASR::UnionInstanceMember_t>(*e)) {
        return &ASR::down_cast<ASR::UnionInstanceMember_t>(e)->m_v;
    } else if (ASR::is_a<ASR::ArrayItem_t>(*e)) {
        return &ASR::down_cast<ASR::ArrayItem_t>(e)->m_v;
    } else if (ASR::is_a<ASR::ArraySection_t>(*e)) {
        return &ASR::down_cast<ASR::ArraySection_t>(e)->m_v;
    } else if (ASR::is_a<ASR::ComplexRe_t>(*e)) {
        return &ASR::down_cast<ASR::ComplexRe_t>(e)->m_arg;
    } else if (ASR::is_a<ASR::ComplexIm_t>(*e)) {
        return &ASR::down_cast<ASR::ComplexIm_t>(e)->m_arg;
    } else if (ASR::is_a<ASR::StringItem_t>(*e)) {
        return &ASR::down_cast<ASR::StringItem_t>(e)->m_arg;
    } else if (ASR::is_a<ASR::StringSection_t>(*e)) {
        return &ASR::down_cast<ASR::StringSection_t>(e)->m_arg;
    }
    return nullptr;
}

// An actual argument as the designator it is, past the change of
// descriptor it may be passed through.
ASR::expr_t *gpu_actual_designator(ASR::expr_t *e) {
    while (ASR::is_a<ASR::ArrayPhysicalCast_t>(*e)) {
        e = ASR::down_cast<ASR::ArrayPhysicalCast_t>(e)->m_arg;
    }
    return e;
}

} // namespace

GpuLiveoutWriteBack::GpuLiveoutWriteBack(Allocator &al_)
        : PassUtils::PassVisitor<GpuLiveoutWriteBack>(al_, nullptr) {
    pass_result.reserve(al, 4);
}

namespace {

// Whether a statement can be left before its end other than by finishing
// it.
class GpuEarlyExitFinder
        : public ASRUtils::BlockBodyWalkVisitor<GpuEarlyExitFinder> {
public:
    bool found = false;
    void visit_Cycle(const ASR::Cycle_t &) { found = true; }
    void visit_Exit(const ASR::Exit_t &) { found = true; }
    void visit_Return(const ASR::Return_t &) { found = true; }
    void visit_GoTo(const ASR::GoTo_t &) { found = true; }
    void visit_Stop(const ASR::Stop_t &) { found = true; }
    void visit_ErrorStop(const ASR::ErrorStop_t &) { found = true; }
};

// Whether a designator names the whole of what it is a part of or a
// component of it: no element or section, which can name another part on
// the next trip of a loop.
bool gpu_component_designator(ASR::expr_t *e) {
    while (ASR::is_a<ASR::StructInstanceMember_t>(*e)) {
        e = ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_v;
    }
    return ASR::is_a<ASR::Var_t>(*e);
}

} // namespace

void GpuLiveoutWriteBack::run(ASR::Function_t &kernel) {
    kernel_scope = kernel.m_symtab;
    Vec<ASR::stmt_t*> body;
    body.reserve(al, kernel.n_body);
    for (size_t i = 0; i < kernel.n_body; i++) {
        ASR::stmt_t *s = kernel.m_body[i];
        GpuEarlyExitFinder exits;
        exits.visit_stmt(*s);
        deferring = !exits.found;
        loops = 0;
        deferred.clear();
        pass_result.n = 0;
        visit_stmt(*s);
        // Where the statement starts in `body`: the stores visit_stmt puts
        // before and after it come with it.
        size_t start = body.size();
        if (pass_result.size() > 0) {
            for (size_t j = 0; j < pass_result.size(); j++) {
                body.push_back(al, pass_result[j]);
            }
            pass_result.n = 0;
        } else {
            body.push_back(al, s);
        }
        if (deferred.empty()) continue;
        // Each flag is cleared before the statement and what is stored
        // before it, and tested after the stores that follow it: a loop
        // whose index has a copy is followed by the store of the index.
        Vec<ASR::stmt_t*> with_flags;
        with_flags.reserve(al, body.size() + 2 * deferred.size());
        const Location &loc = s->base.loc;
        ASR::ttype_t *logical = ASRUtils::TYPE(ASR::make_Logical_t(al, loc,
            4));
        for (size_t j = 0; j < start; j++) {
            with_flags.push_back(al, body[j]);
        }
        for (auto &d : deferred) {
            with_flags.push_back(al, ASRUtils::STMT(ASR::make_Assignment_t(
                al, loc, ASRUtils::EXPR(ASR::make_Var_t(al, loc, d.first)),
                ASRUtils::EXPR(ASR::make_LogicalConstant_t(al, loc, false,
                    logical)), nullptr, false, false, false, false)));
        }
        for (size_t j = start; j < body.size(); j++) {
            with_flags.push_back(al, body[j]);
        }
        for (auto &d : deferred) {
            Vec<ASR::stmt_t*> then;
            then.reserve(al, 1);
            then.push_back(al, d.second);
            with_flags.push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc,
                nullptr, ASRUtils::EXPR(ASR::make_Var_t(al, loc, d.first)),
                then.p, then.n, nullptr, 0)));
        }
        body = with_flags;
    }
    kernel.m_body = body.p;
    kernel.n_body = body.size();
    // The BLOCK and ASSOCIATE constructs of the kernel, whose statements
    // are not statements of the kernel body. A procedure the kernel calls
    // defines its own dummy arguments; the call is what is put back after.
    deferring = false;
    for (auto &item : kernel.m_symtab->get_scope()) {
        if (ASR::is_a<ASR::Block_t>(*item.second)) {
            visit_Block(*ASR::down_cast<ASR::Block_t>(item.second));
        } else if (ASR::is_a<ASR::AssociateBlock_t>(*item.second)) {
            visit_AssociateBlock(
                *ASR::down_cast<ASR::AssociateBlock_t>(item.second));
        }
    }
}

ASR::symbol_t *GpuLiveoutWriteBack::copy_of(ASR::expr_t *designator) {
    ASR::expr_t *root = designator;
    while (ASR::expr_t **base = gpu_designator_base_slot(root)) root = *base;
    if (!ASR::is_a<ASR::Var_t>(*root)) return nullptr;
    ASR::symbol_t *copy = ASR::down_cast<ASR::Var_t>(root)->m_v;
    return shared.count(copy) ? copy : nullptr;
}

ASR::stmt_t *GpuLiveoutWriteBack::put_back(const Location &loc,
        ASR::expr_t *designator, ASR::symbol_t *copy) {
    ASRUtils::ExprStmtDuplicator dup(al);
    ASR::expr_t *target = dup.duplicate_expr(designator);
    ASR::expr_t **at = &target;
    while (ASR::expr_t **base = gpu_designator_base_slot(*at)) at = base;
    *at = dup.duplicate_expr(shared[copy]);
    return ASRUtils::STMT(ASR::make_Assignment_t(al, loc, target,
        dup.duplicate_expr(designator), nullptr, false, false, false, false));
}

void GpuLiveoutWriteBack::define(const Location &loc,
        ASR::expr_t *designator, ASR::symbol_t *copy,
        std::vector<ASR::stmt_t*> &after) {
    if (!deferring || loops == 0 || kernel_scope == nullptr
            || !gpu_component_designator(designator)) {
        after.push_back(put_back(loc, designator, copy));
        return;
    }
    ASR::symbol_t *flag = gpu_new_variable(al, loc, kernel_scope,
        kernel_scope->get_unique_name("__gpu_defined"),
        ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)));
    after.push_back(ASRUtils::STMT(ASR::make_Assignment_t(al, loc,
        ASRUtils::EXPR(ASR::make_Var_t(al, loc, flag)),
        ASRUtils::EXPR(ASR::make_LogicalConstant_t(al, loc, true,
            ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)))),
        nullptr, false, false, false, false)));
    deferred.push_back({flag, put_back(loc, designator, copy)});
}

namespace {

// The scalar parts of `designator`: itself when it is a scalar of an
// intrinsic type, else each scalar component, or component of one. A
// thread keeps a copy of a whole derived-type value only of a type
// without array components that a procedure may define.
void gpu_scalar_parts(Allocator &al, ASR::expr_t *designator,
        std::vector<ASR::expr_t*> &parts) {
    ASR::ttype_t *t = ASRUtils::expr_type(designator);
    if (!ASR::is_a<ASR::StructType_t>(*t)) {
        parts.push_back(designator);
        return;
    }
    ASR::symbol_t *struct_sym = ASRUtils::symbol_get_past_external(
        ASRUtils::get_struct_sym_from_struct_expr(designator));
    for (ASR::Struct_t *st = gpu_struct_definition(struct_sym); st;
            st = st->m_parent ? gpu_struct_definition(st->m_parent)
                : nullptr) {
        for (size_t i = 0; i < st->n_members; i++) {
            ASR::symbol_t *member = st->m_symtab->get_symbol(
                st->m_members[i]);
            if (!member || !ASR::is_a<ASR::Variable_t>(*member)) continue;
            ASRUtils::ExprStmtDuplicator dup(al);
            gpu_scalar_parts(al, ASRUtils::EXPR(
                ASR::make_StructInstanceMember_t(al, designator->base.loc,
                    dup.duplicate_expr(designator), member,
                    ASRUtils::duplicate_type(al, ASRUtils::symbol_type(
                        member)), nullptr)), parts);
        }
    }
}

} // namespace

// A statement that may leave a designator it may define as it was (a
// call, unless the dummy argument is `intent(out)`) leaves another thread
// free to define what it designates in the meantime, so each scalar of it
// is put back only when the statement changed it.
void GpuLiveoutWriteBack::visit_stmt(const ASR::stmt_t &x) {
    if (ASR::is_a<ASR::Assignment_t>(x)
            && entries.count(const_cast<ASR::stmt_t*>(&x))) {
        const ASR::Assignment_t &a = *ASR::down_cast<ASR::Assignment_t>(&x);
        if (ASR::is_a<ASR::Var_t>(*a.m_target)) {
            shared[ASR::down_cast<ASR::Var_t>(a.m_target)->m_v] = a.m_value;
        }
        return;
    }
    // The statements nested in `x` first, in their own statement lists.
    PassUtils::PassVisitor<GpuLiveoutWriteBack>::visit_stmt(x);
    const Location &loc = x.base.loc;
    std::vector<ASR::stmt_t*> before, after;
    parallel_stmt_definitions(x, [&](const ParallelDefinitionSite &d) {
        // What a construct entity is given is not the variable's, and a
        // copy is not defined in an untracked way (parallel_locality.cpp).
        if (d.how == ParallelDefinition::Untracked
                || d.index == ParallelIndex::Construct) {
            return;
        }
        ASR::expr_t *a = gpu_actual_designator(d.designator);
        ASR::symbol_t *copy = copy_of(a);
        if (copy == nullptr) return;
        if (d.how != ParallelDefinition::MayDefine) {
            define(loc, a, copy, after);
            return;
        }
        std::vector<ASR::expr_t*> parts;
        gpu_scalar_parts(al, a, parts);
        for (ASR::expr_t *part : parts) {
            ASRUtils::ExprStmtDuplicator dup(al);
            ASR::symbol_t *saved = gpu_new_variable(al, loc, kernel_scope,
                kernel_scope->get_unique_name("__gpu_before"),
                ASRUtils::duplicate_type(al, ASRUtils::expr_type(part)));
            ASR::expr_t *saved_var = ASRUtils::EXPR(ASR::make_Var_t(al, loc,
                saved));
            before.push_back(ASRUtils::STMT(ASR::make_Assignment_t(al, loc,
                saved_var, dup.duplicate_expr(part), nullptr, false, false,
                false, false)));
            std::vector<ASR::stmt_t*> changed;
            define(loc, part, copy, changed);
            Vec<ASR::stmt_t*> then;
            then.reserve(al, changed.size());
            for (ASR::stmt_t *s : changed) then.push_back(al, s);
            after.push_back(ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
                parallel_value_changed(al, loc, dup.duplicate_expr(part),
                    ASRUtils::EXPR(ASR::make_Var_t(al, loc, saved))),
                then.p, then.n, nullptr, 0)));
        }
    });
    if (after.empty()) return;
    pass_result.n = 0;
    for (ASR::stmt_t *s : before) pass_result.push_back(al, s);
    pass_result.push_back(al, const_cast<ASR::stmt_t*>(&x));
    for (ASR::stmt_t *s : after) pass_result.push_back(al, s);
}

// The loop defines its index, and leaves it with the value it has when the
// loop completes or is left, which visit_stmt puts back after it.
void GpuLiveoutWriteBack::visit_DoLoop(const ASR::DoLoop_t &x) {
    loops++;
    PassUtils::PassVisitor<GpuLiveoutWriteBack>::visit_DoLoop(x);
    loops--;
}

void GpuLiveoutWriteBack::visit_WhileLoop(const ASR::WhileLoop_t &x) {
    loops++;
    PassUtils::PassVisitor<GpuLiveoutWriteBack>::visit_WhileLoop(x);
    loops--;
}

void GpuLiveoutWriteBack::visit_DoConcurrentLoop(
        const ASR::DoConcurrentLoop_t &x) {
    loops++;
    PassUtils::PassVisitor<GpuLiveoutWriteBack>::visit_DoConcurrentLoop(x);
    loops--;
}

namespace {

bool gpu_struct_has_derived_component(ASR::symbol_t *struct_sym) {
    ASR::Struct_t *st = gpu_struct_definition(struct_sym);
    if (!st) return false;
    if (st->m_parent && gpu_struct_has_derived_component(st->m_parent)) {
        return true;
    }
    for (size_t i = 0; i < st->n_members; i++) {
        ASR::symbol_t *member = st->m_symtab->get_symbol(st->m_members[i]);
        if (!member || !ASR::is_a<ASR::Variable_t>(*member)) continue;
        if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(
                ASRUtils::symbol_type(member)))) {
            return true;
        }
    }
    return false;
}

} // namespace

bool gpu_no_kernel_local_struct(SymbolTable *scope,
        const std::string &name, ASR::ttype_t *type) {
    if (ASRUtils::is_array(type) || ASRUtils::is_class_type(type)
            || ASRUtils::is_allocatable_or_pointer(type)
            || !ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(type))) {
        return false;
    }
    ASR::symbol_t *sym = scope->resolve_symbol(name);
    if (sym == nullptr) return false;
    sym = ASRUtils::symbol_get_past_external(sym);
    if (!ASR::is_a<ASR::Variable_t>(*sym)) return false;
    ASR::symbol_t *struct_sym =
        ASR::down_cast<ASR::Variable_t>(sym)->m_type_declaration;
    return gpu_struct_has_allocatable_parts(struct_sym)
        && gpu_struct_has_derived_component(struct_sym);
}

std::set<ASR::Function_t*> gpu_parallel_loop_routines(Allocator &al,
        ASR::TranslationUnit_t &unit, const PassOptions &pass_options) {
    std::set<ASR::Function_t*> routines;
    GpuParallelRegionCollector regions;
    regions.visit_TranslationUnit(unit);
    GpuProcedureImplementations implementations(al, unit, pass_options);
    for (ASR::OMPRegion_t *r : regions.loops) {
        for (ASR::Function_t *fn : reachable_routines(r->m_body, r->n_body,
                implementations)) {
            routines.insert(fn);
        }
    }
    return routines;
}

} // namespace LCompilers
