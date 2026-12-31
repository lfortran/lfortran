#include <libasr/codegen/llvm_startup_constants.h>

#include <cstdint>
#include <cstring>
#include <limits>
#include <string>
#include <unordered_set>

#include <llvm/IR/Constants.h>
#include <llvm/IR/DataLayout.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/GlobalVariable.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/Module.h>
#include <llvm/Transforms/Utils/ModuleUtils.h>

namespace LCompilers {

namespace {

// An array up to this size keeps its static data.
constexpr uint64_t max_static_bytes = 1024 * 1024;
// With more runs, storing them costs more than it saves.
constexpr size_t max_runs = 1024;
// The first priority that is not reserved for the implementation of C
constexpr int constructor_priority = 101;

// The runs of equal elements of an array that are not zero
struct Runs {
    std::vector<uint64_t> first, last;
    std::vector<llvm::Constant*> value;
};

// Find the runs of `array`. Returns false if there are too many. Elements are
// equal if their representations are, so -0.0 is not zero.
bool find_runs(llvm::Constant *array, uint64_t n, Runs &runs) {
    // The elements of a packed constant are only made one at a time from its
    // bytes; other ones are operands, and equal constants are one object.
    auto *packed = llvm::dyn_cast<llvm::ConstantDataSequential>(array);
    const char *data = packed ? packed->getRawDataValues().data() : nullptr;
    const uint64_t size = packed ? packed->getElementByteSize() : 0;
    if (!packed && !llvm::isa<llvm::ConstantArray>(array)) return false;
    // LLVM numbers the elements of a constant with 32 bits
    if (n > std::numeric_limits<unsigned>::max()) return false;
    auto equal = [&](uint64_t i, uint64_t j) {
        return packed ? std::memcmp(data + i*size, data + j*size, size) == 0
            : array->getOperand(i) == array->getOperand(j);
    };
    for (uint64_t i = 0; i < n; ) {
        uint64_t end = i + 1;
        while (end < n && equal(i, end)) end++;
        llvm::Constant *value = array->getAggregateElement(i);
        if (!value->isNullValue()) {
            if (runs.value.size() == max_runs) return false;
            runs.first.push_back(i);
            runs.last.push_back(end - 1);
            runs.value.push_back(value);
        }
        i = end;
    }
    return true;
}

// Whether `type` is that of a number or a logical. One of a derived type can be
// too large to load and store as one value.
bool is_numeric(llvm::Type *type) {
    if (auto *complex = llvm::dyn_cast<llvm::StructType>(type)) {
        return complex->getNumElements() == 2
            && complex->getElementType(0)->isFloatingPointTy()
            && complex->getElementType(1) == complex->getElementType(0);
    }
    return type->isIntegerTy() || type->isFloatingPointTy();
}

llvm::GlobalVariable* make_table(llvm::Module &module, llvm::Constant *values,
        const std::string &name) {
    return new llvm::GlobalVariable(module, values->getType(), true,
        llvm::GlobalValue::PrivateLinkage, values, name);
}

// Append to the function that `builder` is in the loop that stores
// `runs` in `array`, and leave `builder` after it.
void store_runs(llvm::IRBuilder<> &builder, llvm::GlobalVariable *array,
        const Runs &runs) {
    llvm::Module &module = *array->getParent();
    llvm::LLVMContext &context = module.getContext();
    llvm::Function *function = builder.GetInsertBlock()->getParent();
    llvm::Type *i64 = builder.getInt64Ty();
    llvm::Type *element = array->getValueType()->getArrayElementType();
    const std::string name = array->getName().str();
    llvm::GlobalVariable *first = make_table(module,
        llvm::ConstantDataArray::get(context, runs.first), name + ".first");
    llvm::GlobalVariable *last = make_table(module,
        llvm::ConstantDataArray::get(context, runs.last), name + ".last");
    llvm::GlobalVariable *value = make_table(module, llvm::ConstantArray::get(
        llvm::ArrayType::get(element, runs.value.size()), runs.value),
        name + ".value");
    auto address = [&](llvm::GlobalVariable *table, llvm::Value *index) {
        return builder.CreateInBoundsGEP(table->getValueType(), table,
            {builder.getInt64(0), index});
    };

    llvm::BasicBlock *entry = builder.GetInsertBlock();
    llvm::BasicBlock *run_block = llvm::BasicBlock::Create(context, "run", function);
    llvm::BasicBlock *store_block = llvm::BasicBlock::Create(context, "store", function);
    llvm::BasicBlock *next_block = llvm::BasicBlock::Create(context, "next", function);
    llvm::BasicBlock *done_block = llvm::BasicBlock::Create(context, "done", function);
    builder.CreateBr(run_block);

    builder.SetInsertPoint(run_block);
    llvm::PHINode *run = builder.CreatePHI(i64, 2);
    run->addIncoming(builder.getInt64(0), entry);
    // The optimizer can run a constructor that has no loop to go through and
    // make the result the static data again. It does not run volatile loads.
    llvm::LoadInst *run_first = builder.CreateLoad(i64, address(first, run));
    run_first->setVolatile(true);
    llvm::Value *run_last = builder.CreateLoad(i64, address(last, run));
    llvm::Value *run_value = builder.CreateLoad(element, address(value, run));
    builder.CreateBr(store_block);

    builder.SetInsertPoint(store_block);
    llvm::PHINode *index = builder.CreatePHI(i64, 2);
    index->addIncoming(run_first, run_block);
    builder.CreateStore(run_value, address(array, index));
    index->addIncoming(builder.CreateAdd(index, builder.getInt64(1)), store_block);
    builder.CreateCondBr(builder.CreateICmpULT(index, run_last),
        store_block, next_block);

    builder.SetInsertPoint(next_block);
    llvm::Value *next_run = builder.CreateAdd(run, builder.getInt64(1));
    run->addIncoming(next_run, next_block);
    builder.CreateCondBr(builder.CreateICmpULT(next_run,
        builder.getInt64(runs.value.size())), run_block, done_block);
    builder.SetInsertPoint(done_block);
}

} // anonymous namespace

void store_large_constants_at_startup(llvm::Module &module,
        const std::vector<llvm::GlobalVariable*> &arrays) {
    llvm::LLVMContext &context = module.getContext();
    llvm::Function *constructor = nullptr;
    llvm::IRBuilder<> builder(context);
    std::unordered_set<llvm::GlobalVariable*> seen;
    for (llvm::GlobalVariable *array : arrays) {
        if (!seen.insert(array).second) continue;
        // Every thread has its own copy of a threadprivate array, and the
        // constructor runs in one of them.
        if (!array->hasInitializer() || array->isConstant()
                || array->isThreadLocal()
                || !array->getValueType()->isArrayTy()
                || !is_numeric(array->getValueType()->getArrayElementType())
                || module.getDataLayout().getTypeAllocSize(array->getValueType())
                    <= max_static_bytes) continue;
        Runs runs;
        if (!find_runs(array->getInitializer(),
                array->getValueType()->getArrayNumElements(), runs)
                || runs.value.empty()) continue;
        if (constructor == nullptr) {
            constructor = llvm::Function::Create(llvm::FunctionType::get(
                    builder.getVoidTy(), false),
                llvm::GlobalValue::InternalLinkage,
                "__lfortran_store_large_constants", &module);
            constructor->addFnAttr(llvm::Attribute::NoUnwind);
            builder.SetInsertPoint(llvm::BasicBlock::Create(context, "entry",
                constructor));
        }
        array->setInitializer(llvm::Constant::getNullValue(array->getValueType()));
        if (array->hasLocalLinkage()) {
            store_runs(builder, array, runs);
            continue;
        }
        // The dynamic linker can resolve the array of a library that is loaded
        // later to the one of the program, which the program can have changed
        // since. A flag that is resolved in the same way tells whether the
        // array has its initial value.
        llvm::Type *flag_type = builder.getInt8Ty();
        llvm::GlobalVariable *flag = new llvm::GlobalVariable(module, flag_type,
            false, array->getLinkage(), llvm::Constant::getNullValue(flag_type),
            array->getName() + ".initialized");
        flag->setVisibility(array->getVisibility());
        llvm::BasicBlock *init_block = llvm::BasicBlock::Create(context,
            "initialize", constructor);
        llvm::BasicBlock *skip_block = llvm::BasicBlock::Create(context,
            "initialized", constructor);
        builder.CreateCondBr(builder.CreateICmpEQ(
            builder.CreateLoad(flag_type, flag), builder.getInt8(0)),
            init_block, skip_block);
        builder.SetInsertPoint(init_block);
        builder.CreateStore(builder.getInt8(1), flag);
        store_runs(builder, array, runs);
        builder.CreateBr(skip_block);
        builder.SetInsertPoint(skip_block);
    }
    if (constructor == nullptr) return;
    builder.CreateRetVoid();
    llvm::appendToGlobalCtors(module, constructor, constructor_priority);
}

} // namespace LCompilers
