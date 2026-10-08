#ifndef LFORTRAN_LLVM_UTILS_H
#define LFORTRAN_LLVM_UTILS_H

#include "libasr/asr_utils.h"
#include "libasr/assert.h"
#include "libasr/exception.h"
#include <llvm/IR/Value.h>
#include <llvm/IR/Module.h>
#include <llvm/IR/IRBuilder.h>
#include <libasr/asr.h>
#include <libasr/pass/intent_out_deallocate.h>

#include <llvm/Support/Casting.h>
#include <llvm/Support/raw_ostream.h>
#include <libasr/codegen/llvm_compat.h>
#include <map>
#include <set>
#include <string>
#include <unordered_map>
#include <tuple>

#if LLVM_VERSION_MAJOR >= 11
#    define FIXED_VECTOR_TYPE llvm::FixedVectorType
#else
#    define FIXED_VECTOR_TYPE llvm::VectorType
#endif

static inline void llvm_fn_insert_bb(llvm::Function *fn, llvm::BasicBlock *bb) {
#if LLVM_VERSION_MAJOR >= 16
    fn->insert(fn->end(), bb);
#else
    fn->getBasicBlockList().push_back(bb);
#endif
}

namespace LCompilers {
class ASRToLLVMVisitor;

    // Platform dependent fast unique hash:
    static inline uint64_t get_hash(ASR::asr_t *node)
    {
        return (uint64_t)node;
    }


    // Return symbolName
    // Adds unqiue symtab ID for Struct and Union
    inline std::string get_type_key(ASR::symbol_t* sym) {
        sym = ASRUtils::symbol_get_past_external(sym);
        std::string name = ASRUtils::symbol_name(sym);
        if (!name.empty() && name[0] == '~') return name; // global sentinels for UPoly 

        if(ASR::is_a<ASR::Struct_t>(*sym) || ASR::is_a<ASR::Union_t>(*sym)){
            ASR::Module_t* mod = ASRUtils::get_sym_module(sym);
            if(mod) {
                name = ASRUtils::mangle_module_name(ASRUtils::symbol_name(&mod->base)) +
                        std::string(".") + name;
            }
            name += "." + ASRUtils::symbol_symtab(sym)->get_counter();
        }

        return name;
    }
    inline std::string get_type_key(ASR::Struct_t* sym){
        return get_type_key(&sym->base);
    }

    namespace {

    // This exception is used to abort the visitor pattern when an error occurs.
    // This is only used locally in this file, not propagated outside. An error
    // must be already present in ASRToLLVMVisitor::diag before throwing this
    // exception. This is checked with an assert when the CodeGenAbort is
    // caught.
    class CodeGenAbort
    {
    };

    // Local exception that is only used in this file to exit the visitor
    // pattern and caught later (not propagated outside). It accepts an error
    // message that is then appended at the end of ASRToLLVMVisitor::diag.  The
    // `diag` can already contain other errors or warnings.  This is a
    // convenience class. One can also report the error into `diag` directly and
    // call `CodeGenAbort` instead.
    class CodeGenError
    {
        public:
            diag::Diagnostic d;
        public:
            CodeGenError(const std::string &msg)
                : d{diag::Diagnostic(msg, diag::Level::Error, diag::Stage::CodeGen)}
            { }

            CodeGenError(const std::string &msg, const Location &loc)
                : d{diag::Diagnostic(msg, diag::Level::Error, diag::Stage::CodeGen, {
                    diag::Label("", {loc})
                })}
            { }
        };

    }

    namespace LLVMArrUtils {
        class Descriptor;
    }

    namespace LLVM {
        // Returns the function `name` in `module`, declaring it with `type` first if needed.
        static inline llvm::Function* get_or_declare_function(llvm::Module &module,
            const std::string &name, llvm::FunctionType *type)
        {
            llvm::Function *fn = module.getFunction(name);
            if (!fn) {
                fn = llvm::Function::Create(type, llvm::Function::ExternalLinkage,
                    name, &module);
            }
            LCOMPILERS_ASSERT(fn->getFunctionType() == type);
            return fn;
        }

        static inline llvm::Function* get_or_declare_function(llvm::Module &module,
            const std::string &name, llvm::Type *return_type,
            llvm::ArrayRef<llvm::Type*> param_types, bool is_vararg = false)
        {
            return get_or_declare_function(module, name,
                llvm::FunctionType::get(return_type, param_types, is_vararg));
        }
    }

    static inline void printf(llvm::LLVMContext &context, llvm::Module &module,
        llvm::IRBuilder<> &builder, const std::vector<llvm::Value*> &args)
    {
        llvm::Function *fn_printf = LLVM::get_or_declare_function(
            module, "_lfortran_printf",
            llvm::Type::getVoidTy(context),
            {
                llvm::PointerType::getUnqual(llvm::Type::getInt8Ty(context)),  // format
                llvm::PointerType::getUnqual(llvm::Type::getInt8Ty(context)),  // str
                llvm::Type::getInt32Ty(context),                               // str_len
                llvm::Type::getInt32Ty(context),                               // str_kind
                llvm::PointerType::getUnqual(llvm::Type::getInt8Ty(context)),  // end
                llvm::Type::getInt32Ty(context)                                // end_len
            });
        builder.CreateCall(fn_printf, args);
    }


    static inline void print_error(llvm::LLVMContext &context, llvm::Module &module,
        llvm::IRBuilder<> &builder, const std::vector<llvm::Value*> &args)
    {
        llvm::Function *fn_printf = LLVM::get_or_declare_function(
            module, "_lcompilers_print_error",
                llvm::Type::getVoidTy(context), {llvm::Type::getInt8Ty(context)->getPointerTo()}, true);
        builder.CreateCall(fn_printf, args);
    }

    static inline void exit(llvm::LLVMContext &context, llvm::Module &module,
        llvm::IRBuilder<> &builder, llvm::Value* exit_code)
    {
        llvm::Function *fn_exit = LLVM::get_or_declare_function(module, "exit",
                llvm::Type::getVoidTy(context), {llvm::Type::getInt32Ty(context)});
        builder.CreateCall(fn_exit, {exit_code});
    }

    //! Creates a global string pointer safely across LLVM versions
    static inline llvm::Constant* create_global_string_ptr(
        [[maybe_unused]] llvm::LLVMContext &context,
        [[maybe_unused]] llvm::Module &module,
        [[maybe_unused]] llvm::IRBuilder<> &builder, llvm::StringRef Str,
        const llvm::Twine &Name = "", unsigned AddressSpace = 0)
    {
#if LLVM_VERSION_MAJOR <= 7
        // LLVM 7: CreateGlobalStringPtr does not work with ConstantExpr::getGetElementPtr
        // Use bitcast as a workaround. This creates a text relocation warning but works correctly.
        llvm::Constant *StrConstant = llvm::ConstantDataArray::getString(context, Str);
        auto *GV = new llvm::GlobalVariable(
            module, StrConstant->getType(), true,
            llvm::GlobalValue::PrivateLinkage, StrConstant, Name, nullptr,
            llvm::GlobalVariable::NotThreadLocal, AddressSpace);
        GV->setUnnamedAddr(llvm::GlobalValue::UnnamedAddr::Global);
        // Bitcast to i8* - this works but may produce a linker warning about text relocations
        return llvm::ConstantExpr::getBitCast(GV, llvm::Type::getInt8PtrTy(context, AddressSpace));
#else
        // LLVM 8+: Use the standard IRBuilder method
#if LLVM_VERSION_MAJOR >= 20
        return builder.CreateGlobalString(Str, Name, AddressSpace);
#else
        return builder.CreateGlobalStringPtr(Str, Name, AddressSpace);
#endif
#endif
    }

    // Insert the following anywhere inside the LLVM backend to print
    // addresses at runtime:
    // call_print_stacktrace_addresses(context, *module, *builder, {filename, use_colors});
    static inline void call_print_stacktrace_addresses(llvm::LLVMContext &context,
            llvm::Module &module, llvm::IRBuilder<> &builder,
            const std::vector<llvm::Value*> &args)
    {
        llvm::Function *fn = LLVM::get_or_declare_function(
            module, "_lfortran_print_stacktrace_addresses",
            llvm::Type::getVoidTy(context), {
                llvm::Type::getInt8Ty(context)->getPointerTo(),
                llvm::Type::getInt1Ty(context)
            }, true);
        builder.CreateCall(fn, args);
    }

    namespace LLVM {

        // The alignment that a load or store of `type` at `address` can
        // claim when the address is not known to be as aligned as `type`:
        // the alignment LLVM can prove for it. An address received from
        // elsewhere, such as a dummy argument or a pointer, may be the
        // address of a variable that EQUIVALENCE places at an offset the
        // alignment of its type does not divide, so nothing more is claimed
        // for it than what is known. Otherwise none, and the access claims
        // the alignment of `type`.
        llvm::MaybeAlign known_underalignment(llvm::Type *type,
            llvm::Value *address, const llvm::DataLayout &data_layout);
        // Gives a local array stored on the stack (an alloca of at least 16
        // bytes) the 16-byte alignment that malloc gives arrays allocated on
        // the heap. The ABI alignment of an array type is only that of its
        // element, and vector loads and stores of a less aligned array can
        // straddle cache lines. Never lowers the alignment; does nothing if
        // `ptr` is not an alloca.
        void align_stack_array(llvm::Value *ptr,
            const llvm::DataLayout &data_layout);
        // A store that claims only the alignment its address is known to
        // have (known_underalignment).
        llvm::Value* CreateStore(llvm::IRBuilder<> &builder, llvm::Value *x, llvm::Value *y);
        void set_memory_debug(bool state);
        bool use_memory_debug();
        llvm::Value* get_allocator(llvm::LLVMContext &context, llvm::Module &module,
                llvm::IRBuilder<> &builder);
        llvm::Value* lfortran_malloc(llvm::LLVMContext &context, llvm::Module &module,
                llvm::IRBuilder<> &builder, llvm::Value* arg_size);
        llvm::Value* lfortran_malloc_alloc(llvm::LLVMContext &context, llvm::Module &module,
                llvm::IRBuilder<> &builder, llvm::Value* allocator, llvm::Value* arg_size);
        llvm::Value* lfortran_realloc(llvm::LLVMContext &context, llvm::Module &module,
                llvm::IRBuilder<> &builder, llvm::Value* ptr, llvm::Value* arg_size);
        llvm::Value* lfortran_realloc_alloc(llvm::LLVMContext &context, llvm::Module &module,
                llvm::IRBuilder<> &builder, llvm::Value* allocator, llvm::Value* ptr, llvm::Value* arg_size);
        llvm::Value* lfortran_calloc(llvm::LLVMContext &context, llvm::Module &module,
                llvm::IRBuilder<> &builder, llvm::Value* count, llvm::Value* type_size);
        static inline bool is_llvm_struct(ASR::ttype_t* asr_type) {
            return ASR::is_a<ASR::Tuple_t>(*asr_type) ||
                   ASR::is_a<ASR::List_t>(*asr_type) ||
                   ASR::is_a<ASR::StructType_t>(*asr_type) ||
                   ASR::is_a<ASR::Dict_t>(*asr_type);
        }
        // Check if type is represented as a pointer to the backend type.
        // e.g. -> `i64*`
        bool is_inline_descriptor_array(const ASR::ttype_t& asr_type);
        bool is_llvm_pointer(const ASR::ttype_t& asr_type);

        // A non-optional scalar integer, real or logical VALUE dummy
        // argument, which the procedure copies into a local variable, also
        // when the procedure has the bind(c) ABI and the argument is passed
        // by value according to the C ABI.
        static inline bool is_scalar_value_dummy_held_in_local(const ASR::Variable_t& v) {
            if (!v.m_value_attr ||
                    v.m_presence == ASR::presenceType::Optional ||
                    !ASRUtils::is_arg_dummy(v.m_intent)) {
                return false;
            }
            return ASR::is_a<ASR::Integer_t>(*v.m_type) ||
                   ASR::is_a<ASR::UnsignedInteger_t>(*v.m_type) ||
                   ASR::is_a<ASR::Real_t>(*v.m_type) ||
                   ASR::is_a<ASR::Logical_t>(*v.m_type);
        }

        // A non-optional scalar integer, real or logical VALUE dummy
        // argument is passed by value (the same convention as GFortran).
        // VALUE dummies with the bind(c) ABI follow the C ABI and are
        // lowered by the bind(c) specific code paths instead.
        static inline bool is_value_dummy_passed_by_value(const ASR::Variable_t& v) {
            return v.m_abi != ASR::abiType::BindC &&
                is_scalar_value_dummy_held_in_local(v);
        }

        // A scalar VALUE dummy of derived type of a procedure without the
        // bind(c) ABI is passed by reference, and the callee copies the
        // actual argument into a local variable (F2018 15.5.2.4). Each
        // scalar class pointer component of the copy gets its own class
        // wrapper, which the callee frees when it returns. (An optional
        // VALUE dummy is made non-optional by an ASR pass.)
        static inline bool is_struct_value_dummy_copied(const ASR::Variable_t& v) {
            if (!v.m_value_attr || !ASRUtils::is_arg_dummy(v.m_intent) ||
                    !ASR::is_a<ASR::StructType_t>(*v.m_type) ||
                    ASRUtils::is_class_type(v.m_type)) {
                return false;
            }
            ASR::symbol_t* owner = ASR::down_cast<ASR::symbol_t>(
                v.m_parent_symtab->asr_owner);
            return ASR::is_a<ASR::Function_t>(*owner) &&
                ASRUtils::get_FunctionType(ASR::down_cast<ASR::Function_t>(owner))->m_abi
                    != ASR::abiType::BindC;
        }

        // A scalar VALUE dummy of an interoperable derived type of a bind(c)
        // procedure receives its value by the C ABI of the target, as a C
        // function receives a structure passed by value
        // (LLVMUtils::get_bindc_value_struct_arg_type). A dummy with both
        // OPTIONAL and VALUE makes the procedure non-interoperable, so it has
        // no C ABI to follow; it is excluded and keeps the default lowering.
        static inline bool is_bindc_value_struct_dummy(const ASR::Variable_t& v) {
            if (!v.m_value_attr || !ASRUtils::is_arg_dummy(v.m_intent) ||
                    v.m_presence == ASR::presenceType::Optional ||
                    !ASR::is_a<ASR::StructType_t>(*v.m_type) ||
                    ASRUtils::is_class_type(v.m_type) ||
                    !ASR::down_cast<ASR::StructType_t>(v.m_type)->m_is_cstruct ||
                    v.m_parent_symtab->asr_owner == nullptr) {
                return false;
            }
            ASR::symbol_t* owner = ASR::down_cast<ASR::symbol_t>(
                v.m_parent_symtab->asr_owner);
            return ASR::is_a<ASR::Function_t>(*owner) &&
                ASRUtils::get_FunctionType(ASR::down_cast<ASR::Function_t>(owner))->m_abi
                    == ASR::abiType::BindC;
        }

        // A type(c_ptr) dummy argument that is intent(out), intent(inout),
        // or of unspecified intent without VALUE is passed by reference
        // (`void**`). So is an intent(in) TARGET dummy without VALUE, so
        // that it is associated with the actual argument (F2018 15.5.2.4):
        // c_loc of it is the address of the actual, and a pointer associated
        // with it stays associated with the actual after the call. So is
        // every dummy without VALUE of a bind(c) procedure, which is a
        // pointer to a `void*` in C (F2018 18.3.6 p2 (5)). Any other
        // type(c_ptr) dummy is passed by
        // value (`void*`). The function signature, the callee and every call
        // site must agree on this.
        static inline bool is_cptr_dummy_passed_by_reference(const ASR::Variable_t& v) {
            return ASR::is_a<ASR::CPtr_t>(*v.m_type) &&
                (v.m_intent == ASR::intentType::Out ||
                 v.m_intent == ASR::intentType::InOut ||
                 (v.m_intent == ASR::intentType::Unspecified && !v.m_value_attr) ||
                 (v.m_intent == ASR::intentType::In && !v.m_value_attr &&
                  (v.m_target_attr || v.m_abi == ASR::abiType::BindC)));
        }

        // A type(c_ptr) dummy passed by value is copied into local storage on
        // entry, so, like a local variable, it is held as a `void**`.
        static inline bool is_cptr_dummy_passed_by_value(const ASR::Variable_t& v) {
            return ASR::is_a<ASR::CPtr_t>(*v.m_type) &&
                ASRUtils::is_arg_dummy(v.m_intent) &&
                !is_cptr_dummy_passed_by_reference(v);
        }

        // A procedure dummy argument (`m_type_declaration` resolving to a
        // `Function_t` with underlying `FunctionType_t`) that is a procedure
        // pointer or has intent(out)/intent(inout) is passed by reference
        // (`fntype**`); any other procedure dummy is passed by value
        // (`fntype*`). The function signature (`LLVMUtils::convert_args`) and
        // call sites (`ASRToLLVMVisitor::convert_call_args`) must agree on this.
        static inline bool is_procedure_dummy_passed_by_reference(
                const ASR::Variable_t& v) {
            return v.m_type_declaration &&
                ASR::is_a<ASR::Function_t>(
                    *ASRUtils::symbol_get_past_external(v.m_type_declaration)) &&
                ASR::is_a<ASR::FunctionType_t>(
                    *ASRUtils::type_get_past_pointer(v.m_type)) &&
                (ASRUtils::is_pointer(v.m_type) ||
                 v.m_intent == ASR::intentType::Out ||
                 v.m_intent == ASR::intentType::InOut);
        }

        // Returns the terminator of `bb`, or nullptr when `bb` is not
        // terminated yet. `llvm::BasicBlock::getTerminator()` asserts on a
        // block without a terminator from LLVM 23 on, so inspect the last
        // instruction directly: this behaves identically on every LLVM
        // version we support.
        static inline llvm::Instruction* get_terminator(llvm::BasicBlock* bb) {
            if (bb->empty()) {
                return nullptr;
            }
            llvm::Instruction& last_instruction = bb->back();
            return last_instruction.isTerminator() ? &last_instruction : nullptr;
        }

    }

    class LLVMList;
    class LLVMStruct;
    class LLVMTuple;
    class LLVMDictInterface;
    class LLVMSetInterface;

    class LLVMUtils {

        private:

            llvm::LLVMContext& context;
            llvm::IRBuilder<>* builder;
            llvm::AllocaInst *str_cmp_itr;

        public:

            llvm::Value* allocate_zeroed_bytes(llvm::Value* size);

            LLVMTuple* tuple_api;
            LLVMList* list_api;
            LLVMStruct* struct_api;
            LLVMDictInterface* dict_api;
            LLVMSetInterface* set_api;
            LLVMArrUtils::Descriptor* arr_api;
            llvm::Module* module;
            // Constant data of runtime errors, shared within `module`
            std::unordered_map<std::string, llvm::Constant*> runtime_error_strings;
            std::unordered_map<std::string, llvm::Constant*> runtime_error_infos;
            std::string& der_type_name;
            std::map<std::string, llvm::StructType*>& name2dertype;
            std::map<std::string, llvm::StructType*>& name2dercontext;
            std::vector<std::string>& struct_type_stack;
            std::map<std::string, std::string>& dertype2parent;
            std::map<std::string, std::map<std::string, int>>& name2memidx;
            std::unordered_map<std::uint64_t, std::unordered_map<std::string, llvm::Type*>>& arr_arg_type_cache;
            std::map<std::string, std::pair<llvm::Type*, llvm::Type*>>& fname2arg_type;

            LLVMDictInterface* dict_api_lp;
            LLVMDictInterface* dict_api_sc;
            LLVMSetInterface* set_api_lp;
            LLVMSetInterface* set_api_sc;

            CompilerOptions &compiler_options;
            // Whether a definition the linker may merge with identical definitions in
            // other object files is placed in its own COMDAT. A COFF (Windows) linker
            // merges them only then; a Mach-O object file has no COMDATs and merges
            // weak definitions without one.
            bool odr_definitions_use_comdat = true;
            std::map<uint64_t, llvm::Value*> &llvm_symtab; // llvm_symtab_value


            llvm::StructType *complex_type_4, *complex_type_8, *complex_type_10, *complex_type_16;
            llvm::StructType *complex_type_4_ptr, *complex_type_8_ptr;
            llvm::PointerType *character_type;
            llvm::Type* string_descriptor; /* { i8* --DATA-- , i64 --LENGTH-- } */
            // A rank-0 C descriptor (CFI_cdesc_t without dimensions):
            // { i8* base_addr, i64 elem_len, i32 version, i8 rank, i8 type,
            //   i8 attribute, i8 extra }, the fields
            // SimpleCMODescriptor::CFI_FIELD_*. A C descriptor of rank n
            // (SimpleCMODescriptor::get_cfi_type) appends its dimensions.
            llvm::StructType* cfi_scalar_descriptor;
            llvm::Type* vptr_type;
            llvm::Type* dim_descr_type_; // dimension_descriptor type (used with descriptorArrays)
            llvm::FunctionType* struct_copy_functype;
            llvm::FunctionType* struct_value_copy_functype;

            // Allocator support: the allocator is an opaque struct pointer
            // passed to runtime functions for compiler-controlled allocation.
            llvm::Value* allocator_instance = nullptr; // cached global allocator ptr

#if LLVM_VERSION_MAJOR >= 17
            llvm::PointerType* i8_ptr = llvm::PointerType::getUnqual(llvm::Type::getInt8Ty(context));
#else
            llvm::PointerType* i8_ptr = llvm::Type::getInt8PtrTy(context);
#endif
            llvm::IntegerType* i1 = llvm::Type::getInt1Ty(context);
            llvm::IntegerType* i8 = llvm::Type::getInt8Ty(context);
            llvm::IntegerType* i32 = llvm::Type::getInt32Ty(context);
            llvm::IntegerType* i64 = llvm::Type::getInt64Ty(context);
            llvm::Type* void_type = llvm::Type::getVoidTy(context);

            LLVMUtils(llvm::LLVMContext& context,
                llvm::IRBuilder<>* _builder, std::string& der_type_name_,
                std::map<std::string, llvm::StructType*>& name2dertype_,
                std::map<std::string, llvm::StructType*>& name2dercontext_,
                std::vector<std::string>& struct_type_stack_,
                std::map<std::string, std::string>& dertype2parent_,
                std::map<std::string, std::map<std::string, int>>& name2memidx_,
                CompilerOptions &compiler_options_,
                std::unordered_map<std::uint64_t, std::unordered_map<std::string, llvm::Type*>>& arr_arg_type_cache_,
                std::map<std::string, std::pair<llvm::Type*, llvm::Type*>>& fname2arg_type_,
                std::map<uint64_t, llvm::Value*> &llvm_symtab_);
                
            llvm::Value* lfortran_free(llvm::Value* ptr);
            // lfortran_free_nocheck is a variant of lfortran_free that does not check for null pointers before freeing.
            llvm::Value* lfortran_free_nocheck(llvm::Value* ptr);
            llvm::Value* lfortran_free_alloc(llvm::Value* allocator, llvm::Value* ptr);

            // Whether this compilation polls for a cell interrupt
            // (CompilerOptions::cell_interrupts).
            bool cell_interrupts_enabled() const {
                return compiler_options.cell_interrupts;
            }

            // While this is entered, a poll inside a procedure called from the
            // middle of a statement returns instead of abandoning the cell.
            void emit_interrupt_defer(bool enter) {
                if (!cell_interrupts_enabled()) return;
                const char *name = enter
                    ? "_lfortran_interrupt_defer_enter"
                    : "_lfortran_interrupt_defer_leave";
                llvm::Function *fn = LLVM::get_or_declare_function(
                    *module, name, void_type, {});
                builder->CreateCall(fn, {});
            }

            // Ends the program after a runtime error that was printed. A
            // cell (cell_interrupts) fails instead: the runtime returns to
            // the evaluator.
            void emit_error_exit() {
                if (cell_interrupts_enabled()) {
                    llvm::Function *fn = LLVM::get_or_declare_function(
                        *module, "_lcompilers_error_exit", void_type, {});
                    builder->CreateCall(fn, {});
                } else {
                    exit(context, *module, *builder, llvm::ConstantInt::get(
                        context, llvm::APInt(32, 1)));
                }
            }

            // Emit a local getter under native --fast; otherwise cache in entry.
            llvm::Value* get_allocator(llvm::Module* mod);

            llvm::Value* string_format_fortran(const std::vector<llvm::Value*> &args, llvm::Value* decimal_mode=nullptr, llvm::Value* sign_mode=nullptr, llvm::Value* round_mode=nullptr, bool leading_blank=false,
                llvm::Value* dtio_unit=nullptr, llvm::Value* n_dtio=nullptr, llvm::Value* dtio_procs=nullptr);
            llvm::Value* create_gep2(llvm::Type *t, llvm::Value* ds, llvm::Value* idx);
            llvm::Value* create_gep2(llvm::Type *t, llvm::Value* ds, int idx);

            llvm::Value* create_ptr_gep2(llvm::Type* type, llvm::Value* ptr, int idx);
            llvm::Value* create_ptr_gep2(llvm::Type* type, llvm::Value* ptr, llvm::Value* idx);

            llvm::Value* CreateLoad2(llvm::Type *t, llvm::Value *x, bool is_volatile = false);
            llvm::Value* CreateBitCastForStore(llvm::Value* value, llvm::Value* target_ptr);
            llvm::Value* get_array_descriptor_ptr(llvm::Value* value, llvm::Type* arr_type,
                                                  bool is_character_array);

            llvm::Value* CreateGEP2(llvm::Type *t, llvm::Value *x,
                std::vector<llvm::Value *> &idx);
            llvm::Value* CreateGEP2(llvm::Type *type, llvm::Value *x, int idx);

            
            llvm::Value* CreateInBoundsGEP2(llvm::Type *t  , llvm::Value *x, const std::vector<llvm::Value *> &idx);
            llvm::Value* CreateInBoundsGEP2(ASR::ttype_t *t, llvm::Value *x, const std::vector<llvm::Value *> &idx);

            llvm::AllocaInst* CreateAlloca(llvm::Type* type,
                llvm::Value* size=nullptr, std::string Name="",
                bool is_llvm_ptr=false);
            llvm::AllocaInst* CreateAlloca(llvm::IRBuilder<> &builder,
                llvm::Type* type, llvm::Value* size=nullptr, std::string Name="",
                bool is_llvm_ptr=false);

            llvm::Value* allocate_string_descriptor_on_heap(llvm::Type* string_desc_type);
            void ensure_string_descriptor_on_heap(llvm::Type* array_desc_type, llvm::Value* array_desc,
                llvm::Type* string_desc_type);
            // Copies `src_str_desc` into the string descriptor the array descriptor owns.
            void copy_to_own_string_descriptor(llvm::Type* array_desc_type, llvm::Value* array_desc,
                llvm::Type* string_desc_type, llvm::Value* src_str_desc);
            // Sets the data of the string descriptor the array descriptor owns to null.
            void disassociate_own_string_descriptor(llvm::Type* array_desc_type, llvm::Value* array_desc,
                llvm::Type* string_desc_type);
            // Stores a new heap descriptor in `desc_ptr` if it is null; returns the descriptor.
            llvm::Value* ensure_array_descriptor_on_heap(ASR::expr_t* expr, ASR::ttype_t* array_type,
                llvm::Type* desc_type, llvm::Value* desc_ptr);

            /// Check llvm SSA is matching some type.
            void validate_llvm_SSA([[maybe_unused]] llvm::Type* type_to_check_against, [[maybe_unused]] llvm::Value* llvm_SSA);

            llvm::Type* getIntType(int a_kind, bool get_pointer=false);
            llvm::Function* _Deallocate();

            void start_new_block(llvm::BasicBlock *bb);

            /*
             * Set while an ALLOCATE statement is lowered: the block that
             * handles a failed allocation of the storage of one of its
             * allocate-objects (it assigns STAT= or initiates error
             * termination), and the variable that holds the requested
             * number of bytes. `allocate_failure_bb` is nullptr elsewhere.
             */
            llvm::BasicBlock* allocate_failure_bb = nullptr;
            llvm::Value* allocate_failure_size = nullptr;

            /*
             * Branches to `allocate_failure_bb` when `ptr`, the result of
             * an allocation of `size` bytes, is null although `size` is not
             * zero. Does nothing outside an ALLOCATE statement.
             * `on_failure`, if given, is emitted on the failure path before
             * that branch, to undo what was stored before the allocation.
             */
            void check_allocation(llvm::Value* ptr, llvm::Value* size,
                const std::function<void()>& on_failure = nullptr);

            llvm::Value* lfortran_str_cmp(llvm::Value* left_arg, llvm::Value* right_arg,
                                          std::string runtime_func_name, llvm::Module& module);

            /*
            * A Label for runtime error messages
            */
            struct RuntimeLabel {
                bool primary; // primary or secondary label
                std::string message; // format string message
                std::vector<diag::Span> spans; // one or more spans
                std::vector<llvm::Value*> args; // arguments for format string

                RuntimeLabel(const std::string &message, const std::vector<Location> &locations, const std::vector<llvm::Value*> &args = {},
                        bool primary=true) : primary{primary}, message{message}, args{args} {
                    for (auto &loc : locations) {
                        spans.emplace_back(loc);
                    }
                }
            };

            // Returns a constant string for a runtime error message or
            // argument, shared by all runtime errors in the module
            llvm::Constant* get_runtime_error_string(const std::string &str);

            /*
             * Branches on `cond` to a call of the runtime helper that formats
             * and prints the error and exits. The message, labels and spans
             * are emitted as constant data; only the format arguments (first
             * those of `message`, then those of each label) are passed.
             */
            void generate_runtime_error(llvm::Value* cond, const std::string &message,
                const std::vector<RuntimeLabel> &labels, std::string &infile,
                LocationManager& lm, const std::vector<llvm::Value*> &args);

            template<typename... Args>
            void generate_runtime_error(llvm::Value* cond, const std::string &message,
                const std::vector<RuntimeLabel> &labels, std::string &infile,
                LocationManager& lm, Args... args)
            {
                generate_runtime_error(cond, message, labels, infile, lm,
                    std::vector<llvm::Value*>{args...});
            }
            std::string get_llvm_type_as_string(llvm::Type* type);
            /*
                * Checker for the desired type while operating on array of strings.
                To make sure of consistency while working, to avoid llvm IR opaque errors.
                * Only functional when llvm_versions < 17
                * Try to only use with debug mode only.
            */
            bool is_proper_array_of_strings_llvm_var(ASR::ttype_t* type, llvm::Value* str);

            /*
                * Checker for the desired type while operating on strings.
                To make sure of consistency while working, to avoid llvm IR opaque errors.
                * Only functional when llvm_versions < 17
                * Try to only use with debug mode only.
            */
            bool is_proper_string_llvm_variable(ASR::String_t* str_type, llvm::Value* str);

            /*
             * Allocate heap memory for string.
             * Notice : It doesn't set the length.
            */
            void set_string_memory_on_heap(ASR::string_physical_typeType str_physical_type, llvm::Value* str, llvm::Value* len, int64_t char_kind = 1);

            /*
             * Allocate stack memory for string.
             * Notice : It doesn't set the length.
            */
            void set_string_memory_on_stack(ASR::string_physical_typeType str_physical_type, llvm::Value* str, llvm::Value* len, int char_kind = 1);

            /*
                Create a string based on the physical type.
                It's not resposbile of setting up the string.
            */
            llvm::Value* create_string(ASR::String_t* str, std::string name);
            /*
             * Create an empty string descriptor with
             * {data = nullptr, length = 0}
            */
            llvm::Value* create_empty_string_descriptor(std::string name = "");

            /*
                Creates a string descriptor and sets data and length
                based on the passed arguments.
            */
            llvm::Value* create_string_descriptor(llvm::Value* data, llvm::Value* len, std::string name = "");

            /**
             * Clones the state of string
             * A STRING STATE : is the length of it, and the amount of allocated memory.
             * @param s_type is assumed to be a string type reflecting the type of both strings.
             */
            void clone_string_state(llvm::Value*  dest, llvm::Value* src, ASR::String_t* str_type);

            /* 
                Creates a string_descriptor.
                Only allocates it, does not set data or length.
            */
            llvm::Value* create_string_descriptor(std::string name);

            /*
                Creates A StringView
                - It doesn't allocate its own memory.
                - Creates String based on physicalType of ASR::String node.
                - Must provide data of the string on which the view is created.
                - Must provide a length.
            */
            llvm::Value* create_stringView(ASR::String_t* string_t, llvm::Value* data, llvm::Value* len, std::string name);
            
            /*
                Checks if the string length is setable.
                - TRUE if the PhysicalType preserves information about the length (at runtime).
            */
            bool is_string_length_setable(ASR::String_t* string_t);

            /**
             * Gets string's consecutive memory data (char*).
             * @param str_type ASR string type node of the string you're operating on.
             * @param str LLVM physical-string. Pass it in one of these forms (`string_descriptor*`, `char*`)
             * @param get_pointer_to_data flag to get a reference to the `char*` (`char**`). 
             * @return an LLVM value of `char*` or `char**` (based on `get_pointer_to_data` flag)
            */

            llvm::Value* get_string_data(ASR::String_t* str_type, llvm::Value* str, bool get_pointer_to_data=false);

            /**
             * Gets string's length
             * @param str_type ASR string type node of the string you're operating on.
             * @param str LLVM physical-string. Pass it in one of these forms (`string_descriptor*`, `char*`)
             * @param get_pointer_to_data flag to get the length `i64` by reference (`i64*`). 
             * @return an LLVM value of `i64` or `i64*` (based on `get_pointer_to_data` flag)
            */
            llvm::Value* get_string_length(ASR::String_t* str_type, llvm::Value* str, bool get_pointer_to_len=false);

            // Gets string's length and data
            std::pair<llvm::Value*, llvm::Value*> get_string_length_data(ASR::String_t* str_type, llvm::Value* str,
                bool get_pointer_to_data=false, bool get_pointer_to_len=false);
            

            /*
                Calculates the pointer position, And return pointer to it.
            */
            llvm::Value* get_string_element_in_array_(ASR::String_t* str_type, llvm::Value* data, llvm::Value* arr_idx);
            /*
                Gets the desired string element within array
            */
            llvm::Value* get_string_element_in_array(ASR::String_t* str_type, llvm::Value* array_ptr/*PointerArray*/, llvm::Value* arr_idx);

            /*
                Gets an element of a character array stored inline as a flat
                [count*len x i8] blob (bind(C)/SEQUENCE/COMMON struct member):
                element data = blob + idx*len*kind, wrapped in a string view
                descriptor for downstream use.
            */
            llvm::Value* get_inline_string_element(ASR::String_t* str_type,
                llvm::Value* blob_ptr, llvm::Value* idx, std::string name = "");

            /*
                Corresponds to the process of allocating a string.
                e.g. --> `allocate(character(10) :: str)`
                - If deferred length, Use desired amount passed by user.
                - If not deferred length, Use length set by user while declaration.
                - If deferred length, set the desired amount as the current length.
                - If not deferred length, Keep the length set by the user while declaration.
                - If `check_allocated` (an allocatable, not a pointer), stop with a runtime
                  error when the string is already allocated.
            */
            void allocate_allocatable_string(ASR::String_t* str_type,llvm::Value* str, llvm::Value* amount_to_allocate,
                bool check_allocated);

            /*
                Corresponds to the process of allocating an array of strings.
                e.g. --> `allocate(character(10) :: str(7))`
                - If deferred length, Use desired amount passed by user.
                - If not deferred length, Use length set by user while declaration.
                - If deferred length, set the desired amount as the current length.
                - If not deferred length, Keep the length set by the user while declaration.
            */
            void allocate_allocatable_array_of_strings(ASR::String_t* str_type, llvm::Value* str,
                llvm::Value* string_length_to_allocate, llvm::Value* array_size_to_allocte, bool realloc = false);
            
            /*
                Gets the whole memory size needed for array of strings.
                It works only for compile-time arraysize + compile-time string length
            */
            llvm::Value* get_stringArray_whole_size(ASR::ttype_t* type);

            /*
                Allocate the memory needed for an array of strings (on heap), and sets it.
                e.g. --> `character(100) :: arr_of_strings(7)`
                Length is not this function's responsibility.
            */
            void set_array_of_strings_memory_on_heap(ASR::String_t* str_type,llvm::Value* str, 
                llvm::Value* str_len, llvm::Value* array_size, bool realloc = false);

            /*
                Allocate the memory needed for an array of strings (on stack)
                e.g. --> `character(100) :: arr_of_strings(7)`
                Length is not this function's responsibility.
            */
            void set_array_of_strings_memory_on_stack(ASR::String_t* str_type,llvm::Value* str, llvm::Value* str_len, llvm::Value* array_size);


            /*
                * Gets the data pointer of an array of strings
                  based on the physicalType.
                * e.g. --> `character(100) :: arr_of_strings(7)`
                  Returns `i8*`
            */
            llvm::Value* get_stringArray_data(ASR::ttype_t* type, llvm::Value* arr_ptr, bool get_poniter_to_data = false);
            
            /*
                * Gets string length of array of strings
                  based on the physicalType.
                * e.g. --> `character(100) :: arr_of_strings(7)`
                * Returns `int64`
            */
            llvm::Value* get_stringArray_length(ASR::ttype_t* type, llvm::Value* arr_ptr);

            /*
                Frees Strings.
                whether it is a single string or an array of strings.
            */
            void free_strings(ASR::expr_t* expr, llvm::Value* tmp);

            /*
                *String copying src into destination,
                using runtime function.
            */
            llvm::Value* lfortran_str_copy(
                llvm::Value* dest, llvm::Value *src,
                ASR::String_t* dest_str_type, ASR::String_t* src_str_type,
                bool is_dest_allocatable,
                bool dest_always_nonnull = false);

            /*
                Copies every element of a fixed-size `PointerArray` array of
                strings (one string descriptor whose data holds all elements
                back to back) from src into dest. Other layouts of arrays of strings
                are not supported (CodeGenError).
            */
            void copy_fixed_size_array_of_strings(
                llvm::Value* dest, llvm::Value* src,
                ASR::ttype_t* dest_type, ASR::ttype_t* src_type);


            /*
                *String copying src into destination,
                using runtime function with known data.
            */
            llvm::Value* lfortran_str_copy_with_data(
                llvm::Value* lhs_data, llvm::Value *lhs_len,
                llvm::Value* rhs_data, llvm::Value *rhs_len,
                bool is_dest_deferred, bool is_dest_allocatable,
                llvm::Value* char_kind = nullptr,
                bool dest_always_nonnull = false);

            llvm::Value* lfortran_str_convert_kind(
                llvm::Value* src_data, llvm::Value* src_len,
                int32_t src_kind, int32_t dest_kind);

            // Handles string literals ==> e.g. `print *, "HelloWorld"`
            llvm::Value* declare_string_constant(const ASR::StringConstant_t* str_const, bool is_const = true);

            llvm::Value* declare_constant_stringArray(Allocator &al, const ASR::ArrayConstant_t* arr_const, bool is_const = true);
            /*
                Declare + Setup
                string in the global scope of the llvm module.
            */
            llvm::Value* declare_global_string(ASR::String_t* str, std::string initial_data, bool is_const, std::string name = "",
                llvm::GlobalValue::LinkageTypes linkage = llvm::GlobalValue::PrivateLinkage,
                std::string data_name = "",
                bool is_allocatable_or_pointer = false,
                bool is_external_data = false);

            // A global descriptor of the string, or array of strings, of type
            // `str` whose characters are at the constant address `data`
            llvm::Constant* declare_global_string_view(ASR::String_t* str,
                llvm::Constant* data, const std::string &name);

            /*
                * Sets up the global array of strings that's not allocatable.
                * Depends on the fact that PoitnerToDataArray physicalType for strings
                    is the same representation as the string PhysicalType  
            */
            llvm::Value* handle_global_nonallocatable_stringArray(Allocator& al, ASR::Array_t* array_t,
                ASR::expr_t* array_init, std::string name,
                std::string data_name="_data",
                llvm::GlobalValue::LinkageTypes data_linkage=llvm::GlobalValue::PrivateLinkage,
                bool is_external_data = false);

            llvm::Value* is_equal_pointer_string(llvm::Value* left, llvm::Value* right);

            llvm::Value* is_equal_descriptor_string(llvm::Value* left, llvm::Value* right, ASR::String_t* type);

            llvm::Value* is_equal_by_value(llvm::Value* left, llvm::Value* right,
                                           llvm::Module* module, ASR::ttype_t* asr_type);

            llvm::Value* is_ineq_by_value(llvm::Value* left, llvm::Value* right,
                                          llvm::Module* module, ASR::ttype_t* asr_type,
                                          int8_t overload_id);

            // The signed comparison of two integers of the same type, with
            // the overload ids of `is_ineq_by_value`.
            llvm::Value* is_integer_ineq(llvm::Value* left, llvm::Value* right,
                                         int8_t overload_id);
            /**
             * @brief Gets array element if array of classes
             * @param class_symbol   Symbol of the class. Used to create another class type (llvm) that holds the element + VTable.
             * @param struct_type    Used to do checks, and guarantee proper usage.
             * @param array_data_ptr Plain pointer to array.
            */
            llvm::Value* get_class_element_from_array(ASR::Struct_t* class_symbol, ASR::StructType_t* struct_type, llvm::Value* array_data_ptr, llvm::Value* idx);
            llvm::Value* get_class_type_size_from_vptr(llvm::Value* vptr);
            llvm::Value* get_class_type_tag_from_vptr(llvm::Value* vptr);
            llvm::Value* get_polymorphic_array_data_ptr(llvm::Value* base_ptr, llvm::Value* idx, llvm::Value* vptr);

            // Allocate zero-initialized memory for the given LLVM type.
            // Returns a typed pointer (bitcast of malloc+memset result).
            llvm::Value* alloc_zeroed_type(llvm::Type* type);

            // The data of a polymorphic pointer array descriptor is a
            // {vptr, data*} class wrapper owned by the descriptor. It is
            // always on the heap, so that whoever nullifies or finalizes the
            // pointer frees it.
            // Returns the wrapper of `desc` (a `desc_type*`, null if the
            // pointer has no descriptor yet), or null if it has none.
            llvm::Value* get_class_array_wrapper(llvm::Type* desc_type,
                llvm::Value* desc, llvm::Type* wrapper_type);
            // Returns `wrapper`, or a new zeroed heap wrapper if it is null.
            llvm::Value* reuse_or_alloc_class_array_wrapper(
                llvm::Value* wrapper, llvm::Type* wrapper_type);
            // Returns the wrapper of `desc`, allocating one if it has none.
            llvm::Value* get_or_alloc_class_array_wrapper(llvm::Type* desc_type,
                llvm::Value* desc, llvm::Type* wrapper_type);

            // Extract vptr and data pointer from a ONE-wrapper {vptr, i8*}.
            // Also derives elem_size and copy_fn from the vptr.
            struct UpolyWrapperFields {
                llvm::Value* vptr;
                llvm::Value* data;
                llvm::Value* elem_size;
                llvm::Value* copy_fn;
            };
            UpolyWrapperFields extract_upoly_wrapper(
                llvm::Value* wrapper, llvm::Type* wrapper_type);

            // Initialize an unlimited-polymorphic array wrapper from a mold.
            // If mold_is_static_vptr, mold_vptr_or_wrapper is already a vptr;
            // otherwise it's a live runtime wrapper {vptr, data*} to read from.
            void init_mold_upoly_array_data(
                llvm::Value* wrapper, llvm::Value* mold_vptr_or_wrapper,
                llvm::Type* class_type, llvm::Value* num_elements,
                bool mold_is_static_vptr = false,
                const std::function<void()>& on_allocation_failure = nullptr);

            // Initialize string descriptors in a pre-allocated data buffer.
            // Allocates contiguous char data (filled with spaces) and sets
            // each descriptor's pointer and length.
            void init_string_descriptors(llvm::Value* data_mem,
                llvm::Value* num_elements, llvm::Value* str_len);

            // Consolidate per-element string_descriptors into a single
            // string_descriptor with a flat contiguous char buffer.
            llvm::Value* consolidate_char_descriptors(
                llvm::Value* descs_i8, llvm::Value* n_elems_i64);

            // Write back consolidated flat char buffer to original
            // per-element string_descriptors in a polymorphic array.
            void writeback_char_to_polymorphic_descriptors(
                llvm::Value* original_descs_i8, llvm::Value* consolidated_desc,
                llvm::Value* n_elems_i64);

            // Expand a flat char buffer into per-element string_descriptors.
            llvm::Value* expand_flat_to_char_descriptors(
                llvm::Value* flat_data, llvm::Value* char_len,
                llvm::Value* n_elems_i64);
            

            void set_module(llvm::Module* module_);

            llvm::Type* getMemberType(ASR::ttype_t* mem_type,
                ASR::Variable_t* member, llvm::Module* module);

            void createStructTypeContext(ASR::Struct_t* der_type);

            llvm::Type* getStructType(ASR::Struct_t* der_type, llvm::Module* module, bool is_pointer=false);

            llvm::Type* getUnion(ASR::Union_t* union_type,
                llvm::Module* module, bool is_pointer=false);

            llvm::Type* getClassType(ASR::Struct_t* der_type, bool is_pointer=false);

            llvm::Value* get_type_identifier_for_polymorphic_type(ASR::expr_t* arg, llvm::Value* arg_val, 
                ASR::symbol_t* struct_sym, llvm::Module* module, int class_type_id);

            llvm::Type* getFPType(int a_kind, bool get_pointer=false);

            llvm::Type* getComplexType(int a_kind, bool get_pointer=false);
            // Returns LLVM Type Based On String's PhysicalType
            llvm::Type* get_StringType(ASR::ttype_t* type);

            // The struct or union an element of type `m_type_` has is the one
            // of `expr`, or `type_declaration` when there is no expression.
            llvm::Type* get_el_type(ASR::expr_t* expr, ASR::ttype_t* m_type_, llvm::Module* module,
                ASR::symbol_t* type_declaration=nullptr);

            llvm::Type* get_dict_type(ASR::expr_t* dict_expr, ASR::ttype_t* asr_type, llvm::Module* module,
                ASR::symbol_t* type_declaration=nullptr);

            llvm::Type* get_set_type(ASR::expr_t* set_expr, ASR::ttype_t* asr_type, llvm::Module* module,
                ASR::symbol_t* type_declaration=nullptr);

            // The type of a list of `el_type` elements, laid out as
            // `el_llvm_type` of kind `a_kind`; the second form lays the
            // element out itself.
            llvm::Type* get_list_type(llvm::Type* el_llvm_type, ASR::ttype_t* el_type,
                int32_t a_kind, llvm::Module* module);
            llvm::Type* get_list_type(ASR::ttype_t* el_type, llvm::Module* module);

            llvm::FunctionType* get_function_type(const ASR::Function_t &x, llvm::Module* module);

            // Pointer to a function of the opaque procedure type `x`: no
            // parameters, returning the explicit result type or void. The
            // result is lowered as `get_function_type` lowers it, so that a
            // procedure declared with the opaque type has this type; a
            // result returned through a pointer (complex(8) on Windows, a
            // derived type) becomes the only parameter.
            llvm::PointerType* get_opaque_procedure_ptr_type(const ASR::FunctionType_t &x,
                llvm::Module* module);

            // The type a procedure returns a complex(a_kind) result as, by
            // the platform C ABI; null when the result is instead returned
            // through a leading pointer argument (complex(8) on Windows).
            llvm::Type* get_complex_return_type(int a_kind);

            // Convert complex return value from platform ABI to internal representation
            // (\<2 x float\>, i64 on Windows, etc.) to the internal complex_4 struct.
            llvm::Value* complex_function_return_abi_to_internal(llvm::Value* abi_val,
                ASR::ttype_t* return_var_type0);

            std::vector<llvm::Type*> convert_args(const ASR::Function_t &x, llvm::Module* module);

            // The C ABI the target passes structures by value with
            enum class CStructABI {
                Other,       // unchanged: passed by reference
                X86_64_SysV, // Linux, macOS, BSD on x86-64
                X86_64_Win64,
                AArch64,     // AAPCS64, also Apple's
            };
            CStructABI get_c_struct_abi();

            // How the C ABI passes and returns a complex(4) value: by the
            // target, except on Windows, which the platform decides
            enum class CComplex4ABI {
                Vector, // <2 x float>: x86-64 System V and other targets
                Int64,  // i64: Windows
                HFA,    // {float, float} result, [2 x float] argument: AArch64
            };
            CComplex4ABI get_c_complex4_abi();

            // The type a C function receives a complex(4) value passed by
            // value as
            llvm::Type* get_c_complex4_arg_type();

            // The parameter type a C function receives the structure `st`
            // passed by value as, by the C ABI of the target: a type the
            // structure is coerced to if it is passed in registers, or a
            // pointer to it otherwise (to a copy that the caller makes, or
            // for x86-64 System V to a `byval` copy in the argument area).
            // `free_int_regs` and `free_sse_regs` count the System V
            // registers that the arguments before it left; they are updated.
            llvm::Type* get_bindc_value_struct_arg_type(llvm::StructType* st,
                int& free_int_regs, int& free_sse_regs);

            // Whether a pointer that a C function receives a structure
            // passed by value as is a `byval` pointer (x86-64 System V)
            bool bindc_value_struct_ptr_is_byval();

            // The argument passing the structure that `struct_ptr` points to
            // to a parameter of `param_type` (get_bindc_value_struct_arg_type)
            llvm::Value* bindc_value_struct_to_arg(llvm::Value* struct_ptr,
                llvm::StructType* st, llvm::Type* param_type);

            // A local copy of the structure a parameter of a coerced type
            // (get_bindc_value_struct_arg_type) receives
            llvm::Value* bindc_value_struct_from_arg(llvm::Value* arg,
                llvm::StructType* st, const std::string& name);

            // The metadata kind marking the copies that are passed as
            // `byval` arguments; add_bindc_byval_call_attributes() gives the
            // calls they are passed to the attribute
            static constexpr const char* bindc_byval_md = "lcompilers.bindc_byval";
            // The attributes of a `byval` pointer to a structure of type `t`
            std::vector<llvm::Attribute> get_bindc_byval_attributes(llvm::Type* t);
            void add_bindc_byval_call_attributes(llvm::Module& m);

            // The LLVM return type a C function returns the structure `st`
            // by value as, by the C ABI of the target, or nullptr if returned
            // via a hidden first `sret` pointer parameter.
            llvm::Type* get_bindc_struct_return_type(llvm::StructType* st);
            bool is_bindc_struct_sret_function(const ASR::Function_t& x,
                llvm::Module* module);
            // Coerces the structure pointed to by `struct_ptr` into a value of
            // `ret_type` (get_bindc_struct_return_type) to return from a bind(c)
            // function.
            llvm::Value* bindc_struct_to_ret(llvm::Value* struct_ptr,
                llvm::StructType* st, llvm::Type* ret_type);
            // The attributes of an `sret` pointer parameter for structure `t`
            std::vector<llvm::Attribute> get_bindc_sret_attributes(llvm::Type* t);

            std::vector<llvm::Type*> convert_args(ASR::Function_t* fn, ASR::FunctionType_t* x);

            llvm::Value* get_array_size(llvm::Value* array_ptr, llvm::Type* array_llvm_type, ASR::ttype_t* array_asr_type, ASRToLLVMVisitor *asr_to_llvm_visitor);

            // Number of elements read from the descriptor at runtime, as i64.
            llvm::Value* get_descriptor_array_size(llvm::Value* array_ptr, llvm::Type* array_llvm_type);


            llvm::Type* get_type_from_ttype_t(ASR::expr_t* arg_expr, ASR::ttype_t* asr_type,
                ASR::symbol_t *type_declaration, ASR::storage_typeType m_storage,
                bool& is_array_type, bool& is_malloc_array_type, bool& is_list,
                ASR::dimension_t*& m_dims, int& n_dims, int& a_kind, llvm::Module* module,
                ASR::abiType m_abi=ASR::abiType::Source);

            llvm::Type* get_type_from_ttype_t_util(ASR::expr_t* expr, ASR::ttype_t* asr_type,
                                                   llvm::Module* module,
                                                   ASR::abiType asr_abi = ASR::abiType::Source);
            llvm::Type* get_type_from_ttype_t_util(ASR::ttype_t* asr_type, ASR::symbol_t* type_decl,
                                                   llvm::Module* module,
                                                   ASR::abiType asr_abi = ASR::abiType::Source);

            llvm::Type* get_arg_type_from_ttype_t(ASR::expr_t* arg_expr, ASR::ttype_t* asr_type,
                ASR::symbol_t *type_declaration, ASR::abiType m_abi, ASR::abiType arg_m_abi,
                ASR::storage_typeType m_storage, bool arg_m_value_attr, int& n_dims,
                int& a_kind, bool& is_array_type, ASR::intentType arg_intent, llvm::Module* module,
                bool get_pointer=true);

            void set_dict_api(ASR::Dict_t* dict_type);

            llvm::Type* get_dict_sc_kvp_type(ASR::ttype_t* key_type, ASR::ttype_t* value_type);

            void set_set_api(ASR::Set_t* set_type);

            // `finalize_dest` is an i1 that says whether `dest` is finalized
            // before it is defined; nullptr means that it is. It is false when
            // `dest` has just been allocated, so the copy defines it rather
            // than assigning to it.
            void deepcopy(ASR::expr_t* src_expr, llvm::Value* src, llvm::Value* dest,
                ASR::ttype_t* asr_dest_type, ASR::ttype_t* asr_src_type, llvm::Module* module,
                bool use_defined_assignment = false, llvm::Value* finalize_dest = nullptr);

            // A scalar class pointer is a heap-allocated class wrapper
            // {vptr, data*} owned by the pointer (freed by nullify and
            // finalization). Make the class pointer stored at `dest` hold
            // the contents of `src_wrapper` in its own wrapper, as pointer
            // assignment does, or be null if `src_wrapper` is null.
            void copy_class_pointer_wrapper(llvm::Value* src_wrapper, llvm::Value* dest,
                llvm::Type* wrapper_type);

            // Calls `fn` with the address of each scalar class pointer
            // component stored in the object `ptr` of type `struct_sym`
            // (including those of its parent and of its nested derived-type
            // components that are neither allocatable nor pointers), and
            // the type of its class wrapper. Returns whether there are any;
            // with `ptr` null, only returns that.
            bool visit_class_pointer_components(ASR::Struct_t* struct_sym, llvm::Value* ptr,
                llvm::Module* module, const std::function<void(llvm::Value*, llvm::Type*)>& fn);

            llvm::Value* convert_kind(llvm::Value* val, llvm::Type* target_type);


            // Note: `llvm_utils->create_if_else` and `create_loop` are optional APIs
            // that do not have to be used. Many times, for more complicated
            // things, it might be more readable to just use the LLVM API
            // without any extra layer on top. In some other cases, it might
            // be more readable to use this abstraction.
            // The `if_block` and `else_block` must generate one or more blocks. In
            // addition, the `if_block` must not be terminated, we terminate it
            // ourselves. The `else_block` can be either terminated or not.

            llvm::Value* to_i1(llvm::Value* cond) {
                if (cond->getType()->isIntegerTy(1)) {
                    return cond;
                }
                return builder->CreateICmpNE(
                    cond, llvm::ConstantInt::get(cond->getType(), 0));
            }

            template <typename IF, typename ELSE>
            void create_if_else(llvm::Value * cond, IF if_block, ELSE else_block, const char *name,
                                std::vector<llvm::BasicBlock*> &loop_or_block_end,
                                std::vector<std::string> &loop_or_block_end_names) {
                cond = to_i1(cond);
                llvm::Function *fn = builder->GetInsertBlock()->getParent();

                std::string if_name;
                llvm::BasicBlock *thenBB = nullptr;
                llvm::BasicBlock *elseBB = nullptr;
                llvm::BasicBlock *mergeBB = nullptr;
                if (name) {
                    if_name = std::string(name);
                    std::string if_cont_name = if_name + ".ifcont";
                    thenBB = llvm::BasicBlock::Create(context, if_name + ".then", fn);
                    elseBB = llvm::BasicBlock::Create(context, if_name + ".else");
                    mergeBB = llvm::BasicBlock::Create(context, if_cont_name);
                    loop_or_block_end.push_back(mergeBB);
                    loop_or_block_end_names.push_back(if_cont_name);
                } else {
                    thenBB = llvm::BasicBlock::Create(context, "then", fn);
                    elseBB = llvm::BasicBlock::Create(context, "else");
                    mergeBB = llvm::BasicBlock::Create(context, "ifcont");
                }

                builder->CreateCondBr(cond, thenBB, elseBB);
                builder->SetInsertPoint(thenBB); {
                    if_block();
                }
                builder->CreateBr(mergeBB);

                start_new_block(elseBB); {
                    else_block();
                }
                if (name) {
                    loop_or_block_end.pop_back();
                    loop_or_block_end_names.pop_back();
                }
                start_new_block(mergeBB);
            }

            // Overload with defaults
            template <typename IF, typename ELSE>
            void create_if_else(llvm::Value *cond, IF if_block, ELSE else_block, const char *name = nullptr) {
                static std::vector<llvm::BasicBlock*> dummy_blocks;
                static std::vector<std::string> dummy_names;
                create_if_else(cond, if_block, else_block, name, dummy_blocks, dummy_names);
            }

            template <typename Cond, typename Body>
            void create_loop(const char *name, Cond condition, Body loop_body){
                std::string loop_name;
                if (name) {
                    loop_name = std::string(name);
                } else {
                    loop_name = "loop";
                }

                std::string loophead_name = loop_name + ".head";
                std::string loopbody_name = loop_name + ".body";
                std::string loopend_name = loop_name + ".end";

                llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, loophead_name);
                llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, loopbody_name);
                llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, loopend_name);

                // head
                start_new_block(loophead); {
                    llvm::Value* cond = to_i1(condition());
                    builder->CreateCondBr(cond, loopbody, loopend);
                }

                // body
                start_new_block(loopbody); {
                    loop_body();
                    builder->CreateBr(loophead);
                }

                // end
                start_new_block(loopend);
            }

            /**
             *@class StringFormatReturn
             *
             *@brief Holds return of `_lcompilers_string_format_fortran` 
             *        for the consumer of the return to free it after consumtion (print, write, ..).
             *
             *@details ** `_lcompilers_string_format_fortran` return a `char*` which needs
             *              to be freed by the consumer of that string.
             *         ** It complains if current return wasn't freed.
             */ 

            class StringFormatReturn {
                LLVMUtils   *llvmUtils_instance_;
                llvm::Value *return_val = nullptr; // Holds `_lcompilers_string_format_fortran()` call return
                bool previous_one_freed() { return return_val == nullptr; }

            public:

                StringFormatReturn(LLVMUtils *instance): llvmUtils_instance_(instance) {}

                /// Check that nothing is pending to be freed.
                bool all_clean(){ return return_val == nullptr; }
                
                void set(llvm::Value* val) {
                    LCOMPILERS_ASSERT_MSG(previous_one_freed(),
                                          "Previous StringFormatReturn not freed")
                    return_val = val;
                }

                void free() { // This is runtime lib allocated memory -- Isolate away from compiler's memory debug path
                    if(!return_val) return;
                    llvmUtils_instance_->lfortran_free(return_val);
                    return_val = nullptr;
                }
            };
            StringFormatReturn stringFormat_return {this};
    }; // LLVMUtils
    
    /**
     * @class LLVMFinalize
     * @brief Finalize variables before exiting their scope.
     * @details 
     *
     * @see doc/src/llvm_utils.md 
     */
    class LLVMFinalize final {
    private:

        std::unique_ptr<LLVMUtils>                                  &llvm_utils_;
        std::unique_ptr<llvm::IRBuilder<>>                          &builder_;
        Allocator                                                   &al_;
        ASRToLLVMVisitor                                            &asr_to_llvm_visitor_;
        std::map<uint64_t, llvm::Function*>                         &llvm_symtab_fn_;
        std::map<std::pair<bool, std::string>, llvm::Function*>     type_finalizer_cache_;
        bool invoke_user_finalizers_ = true;

        struct RestoreMode {
            bool &mode;
            bool saved;
            ~RestoreMode() { mode = saved; }
        };

    public:
        /// The vtable slot of the function that finalizes an object of the
        /// dynamic type of a polymorphic entity, relative to the vtable pointer.
        static constexpr int vtable_finalize_slot = 2;
        /// The vtable slot of the function that frees the memory of the object
        /// without calling final subroutines.
        static constexpr int vtable_free_slot = 3;

        LLVMFinalize(ASRToLLVMVisitor &asr_to_llvm_visitor,
            std::unique_ptr<LLVMUtils> &llvm_utils, std::unique_ptr<llvm::IRBuilder<>> &builder, Allocator& al,
            std::map<uint64_t, llvm::Function*> &llvm_symtab_fn)  
        :   llvm_utils_(llvm_utils), builder_(builder), al_(al), asr_to_llvm_visitor_(asr_to_llvm_visitor),
            llvm_symtab_fn_(llvm_symtab_fn){}

        /// The parent type of `struct_sym`, or nullptr if it has none.
        static ASR::Struct_t* get_parent_struct(ASR::Struct_t* const struct_sym) {
            if (struct_sym->m_parent == nullptr) return nullptr;
            return ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(struct_sym->m_parent));
        }

        /// Whether `struct_sym` or one of its ancestors has a final subroutine.
        static bool chain_has_final_procedure(ASR::Struct_t* struct_sym) {
            for (; struct_sym != nullptr; struct_sym = get_parent_struct(struct_sym)) {
                if (struct_sym->n_member_functions > 0) return true;
            }
            return false;
        }

        static bool is_stack_allocated_fixed_string(const ASR::Variable_t* v) {
            if (v->m_intent != ASR::intentType::Local ||
                v->m_storage != ASR::storage_typeType::Default) {
                return false;
            }
            if (!ASRUtils::is_string_only(v->m_type) ||
                !ASRUtils::is_descriptorString(v->m_type) ||
                ASRUtils::is_allocatable_or_pointer(v->m_type)) {
                return false;
            }
            if (!v->m_parent_symtab || !v->m_parent_symtab->asr_owner ||
                !ASR::is_a<ASR::symbol_t>(*v->m_parent_symtab->asr_owner) ||
                !ASR::is_a<ASR::Function_t>(*ASR::down_cast<ASR::symbol_t>(v->m_parent_symtab->asr_owner))) {
                return false;
            }
            ASR::String_t* st = ASRUtils::get_string_type(v->m_type);
            if (st->m_len_kind != ASR::string_length_kindType::ExpressionLength ||
                !st->m_len || !ASRUtils::is_value_constant(st->m_len)) {
                return false;
            }
            int64_t len = 0;
            if (!ASRUtils::extract_value(st->m_len, len) || len < 0 || st->m_kind <= 0) {
                return false;
            }
            return len <= 4096 / st->m_kind;
        }

        static bool is_arena_allocated_variable(const ASR::Variable_t* v,
                const CompilerOptions &co) {
            if (co.po.stack_arrays || LLVM::use_memory_debug()) {
                return false;
            }
            if (v->m_storage != ASR::storage_typeType::Default ||
                v->m_intent != ASR::intentType::Local ||
                !ASRUtils::has_own_storage(*v)) {
                return false;
            }
            if (!v->m_parent_symtab || !v->m_parent_symtab->asr_owner) {
                return false;
            }
            ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(
                v->m_parent_symtab->asr_owner);
            if (!ASR::is_a<ASR::Function_t>(*owner) &&
                !ASR::is_a<ASR::Program_t>(*owner) &&
                !ASR::is_a<ASR::Block_t>(*owner) &&
                !ASR::is_a<ASR::AssociateBlock_t>(*owner)) {
                return false;
            }
            if (!ASR::is_a<ASR::Array_t>(*v->m_type)) {
                return false;
            }
            ASR::ttype_t* element = ASRUtils::extract_type(v->m_type);
            return ASRUtils::is_integer(*element) || ASRUtils::is_real(*element) ||
                   ASRUtils::is_complex(*element) || ASRUtils::is_logical(*element);
        }

    private:


        /**
         * Finalizes type by directly dispatching to the corresponding finalizer.
         *
         * @param ptr llvm ptr to the type (instance) we're finalizing.
         * @param t ASR type
         * @param struct_sym Struct symbol that could be related to `t` (if it contains structType), nullptr otherwise.
         * @param in_struct This type (instance) is inside a struct type or not -- Useful for arrays.
         */
        void finalize(llvm::Value* const ptr, ASR::ttype_t* const t, ASR::Struct_t* const struct_sym, const bool in_struct){
            if(!is_finalizable_type(t, struct_sym, in_struct)) { return; }
            
            if(ASRUtils::is_allocatable(t)){
                finalize_allocatable(ptr, t, struct_sym, in_struct);
            } else if(ASRUtils::is_pointer(t)) {
                finalize_pointer(ptr, t, struct_sym, in_struct);
            } else {
                finalize_type(ptr, t, struct_sym);
            }
        }

        void finalize_variable(ASR::Variable_t* const v){
            if(not_finalizable_variable(v)) return;
            if (is_stack_allocated_fixed_string(v)) return;
            if (is_arena_allocated_variable(v, llvm_utils_->compiler_options)) return;
            if (llvm_utils_->compiler_options.po.stack_arrays &&
                    ASR::is_a<ASR::Array_t>(*v->m_type)) {
                ASR::ttype_t* element = ASRUtils::extract_type(v->m_type);
                // declare_vars allocates ordinary numeric arrays on the
                // stack in this mode. They have no element resources to
                // finalize; their scope reclaims storage, not the allocator.
                // Allocatable and pointer arrays do not enter this branch.
                if (ASRUtils::is_integer(*element) || ASRUtils::is_real(*element) ||
                        ASRUtils::is_complex(*element) || ASRUtils::is_logical(*element)) {
                    return;
                }
            }
            if(!is_finalizable_type(v->m_type, get_struct_sym(v), false)) return;
            LCOMPILERS_ASSERT_MSG(!is_struct_symtab(v->m_parent_symtab), "Struct members don't use this function")

            RestoreMode restore{invoke_user_finalizers_, invoke_user_finalizers_};
            auto* const owner = ASRUtils::get_asr_owner(&v->base);
            if (ASR::is_a<ASR::Program_t>(*owner) || ASR::is_a<ASR::Module_t>(*owner)) {
                // Image teardown releases the whole value's storage without FINAL.
                invoke_user_finalizers_ = false;
            }
            insert_BB_for_readability((std::string("Finalize_Variable_") + v->m_name).c_str());

            auto const llvm_var = get_llvm_var(v);
            auto* const struct_sym = get_struct_sym(v);
            if (LLVM::is_struct_value_dummy_copied(*v)) {
                // A dummy argument is not finalized (F2018 7.5.6.3): only
                // free the memory that the procedure's copy owns.
                with_final_subroutines(false, [&]() {
                    finalize(llvm_var, v->m_type, struct_sym, false);
                });
                return;
            }
            with_final_subroutines(
                invoke_user_finalizers_ &&
                v->m_storage != ASR::storage_typeType::TemporaryValue, [&]() {
                    // An array temporary that an ASR pass made, such as the one that
                    // holds an array constructor, has function results as its
                    // elements: each of them is an entity of its own.
                    check_userDefinedFinalizer_then_finalize(llvm_var, v->m_type, struct_sym, false,
                        ASRUtils::is_compiler_generated_name(v->m_name));
            });

            // For non-allocatable DescriptorArray of strings, the cached
            // finalize function only frees the character data but not the
            // heap-allocated string_descriptor array itself.  We must free
            // it here.  (Allocatable arrays use a stack-allocated initial
            // string_descriptor, so this only applies to non-allocatable.)
            if (!ASRUtils::is_allocatable(v->m_type) && !ASRUtils::is_pointer(v->m_type)) {
                ASR::ttype_t* t_past = ASRUtils::type_get_past_allocatable_pointer(v->m_type);
                if (ASRUtils::is_array_t(t_past)) {
                    ASR::Array_t* arr_t = ASR::down_cast<ASR::Array_t>(t_past);
                    if (arr_t->m_physical_type == ASR::array_physical_typeType::DescriptorArray
                        && ASRUtils::extract_type(t_past)->type == ASR::ttypeType::String) {
                        llvm::Type* arr_llvm_t = get_llvm_type(t_past, struct_sym);
                        llvm::Type* elem_llvm_t = get_llvm_type(arr_t->m_type, struct_sym);
                        llvm::Value* data = builder_->CreateLoad(
                            elem_llvm_t->getPointerTo(),
                            llvm_utils_->create_gep2(arr_llvm_t, llvm_var, 0));
                        llvm_utils_->lfortran_free_nocheck(data);
                    }
                }
            }
        }

        /**
         * @param elements_are_entities The elements of the array `ptr` are
         *        finalized one by one as scalar entities, rather than the
         *        array as one entity.
         */
        void check_userDefinedFinalizer_then_finalize(llvm::Value* ptr, ASR::ttype_t* type, ASR::Struct_t* struct_sym, bool in_struct,
                bool elements_are_entities = false){
            if (elements_are_entities && !ASRUtils::is_allocatable_or_pointer(type)
                    && ASRUtils::is_array(type) && struct_sym
                    && !ASRUtils::is_class_type(ASRUtils::extract_type(type))) {
                finalize_array(ptr, type, struct_sym, true);
                return;
            }
            // Call user-defined FINAL procedures for non-allocatable struct
            // locals at scope exit (Fortran 2018 §7.5.6.3).
            // Allocatable scalars are handled by finalize_allocatable; arrays
            // finalize each type level and its components in finalize_array.
            if (invoke_user_finalizers_ && struct_sym != nullptr && !ASRUtils::is_pointer(type)
                    && chain_has_final_procedure(struct_sym)) {
                ASR::ttype_t* v_type_past =
                    ASRUtils::type_get_past_allocatable_pointer(type);
                // F2018 7.5.6.2 step 1: the final subroutine whose dummy
                // argument has the rank of the entity, or else an elemental
                // one called for every element.  A nonelemental final
                // subroutine of any other rank is not called.
                int rank = ASRUtils::extract_n_dims_from_ttype(v_type_past);
                if (rank == 0) {
                    if (!ASRUtils::is_allocatable(type)) {
                        call_final_procedure(select_final_procedure(struct_sym, 0),
                            ptr, v_type_past, struct_sym);
                    }
                } else if (!ASRUtils::is_allocatable(type)
                        && ASRUtils::is_class_type(ASRUtils::extract_type(v_type_past))) {
                    call_final_procedure(select_final_procedure(struct_sym,
                            elements_are_entities ? 0 : rank),
                        ptr, v_type_past, struct_sym);
                }
            }

            finalize(ptr, type, struct_sym, in_struct);
        }

        /**
         * Calls the final subroutine `final_proc` (if not null) for the entity
         * `ptr` of type `type` (past allocatable/pointer). For an array, a
         * dummy argument of the array's rank receives the whole array;
         * otherwise `final_proc` is called for every element.
         *
         * @param final_struct The type that `final_proc` is a final
         *        subroutine of: `struct_sym` (the default) or one of its
         *        ancestors, whose final subroutine then finalizes the parent
         *        component of that type (F2018 7.5.6.2 step 3).
         */
        void call_final_procedure(ASR::Function_t* const final_proc, llvm::Value* const ptr,
                ASR::ttype_t* const type, ASR::Struct_t* const struct_sym,
                ASR::Struct_t* const final_struct = nullptr) {
            if (final_proc == nullptr || !invoke_user_finalizers_) return;
            uint64_t fh = get_hash((ASR::asr_t*)final_proc);
            if (llvm_symtab_fn_.find(fh) == llvm_symtab_fn_.end()) return;
            llvm::Function* final_fn = llvm_symtab_fn_[fh];
            int rank = ASRUtils::extract_n_dims_from_ttype(type);
            int dummy_rank = ASRUtils::extract_n_dims_from_ttype(
                ASRUtils::expr_type(final_proc->m_args[0]));
            // The final subroutine runs inside the statement that is leaving
            // the entity. A poll in it must not abandon that statement.
            llvm_utils_->emit_interrupt_defer(true);
            if (rank == 0) {
                builder_->CreateCall(final_fn, {builder_->CreateBitCast(ptr,
                    final_fn->getFunctionType()->getParamType(0))});
            } else if (dummy_rank == rank) {
                call_array_final(final_fn, final_proc, ptr, type, struct_sym,
                    final_struct == nullptr ? struct_sym : final_struct);
            } else {
                call_final_per_element(final_fn, ptr, type, struct_sym);
            }
            llvm_utils_->emit_interrupt_defer(false);
        }

        /**
         * Finalize a nonpolymorphic array without freeing its data buffer.
         * Each level's own FINAL precedes its components, and the parent
         * array is finalized afterward (F2018 7.5.6.2, ordered steps 1-3).
         * The original element layout is retained for the strided parents.
         *
         * @param rank 0 when the elements of the array are finalized as
         *        scalar entities of their own, otherwise the array's rank.
         */
        void finalize_array_entity(llvm::Value* const ptr, ASR::ttype_t* const arr_type,
                ASR::Struct_t* const struct_sym, const int rank) {
            auto* arr = ASR::down_cast<ASR::Array_t>(arr_type);
            LCOMPILERS_ASSERT(!ASRUtils::is_class_type(arr->m_type));
            if (!is_finalizable_type(arr->m_type, struct_sym, false)) return;
            auto* element_type = get_llvm_type(arr->m_type, struct_sym);
            auto* array_type = get_llvm_type(arr_type, struct_sym);
            bool descriptor = arr->m_physical_type == ASR::DescriptorArray;
            llvm::Value* data = descriptor
                ? builder_->CreateLoad(element_type->getPointerTo(),
                    llvm_utils_->create_gep2(array_type, ptr, 0))
                : builder_->CreateBitCast(ptr, element_type->getPointerTo());
            llvm_utils_->create_if_else(builder_->CreateIsNotNull(data), [&]() {
                auto* size = descriptor
                    ? llvm_utils_->get_descriptor_array_size(ptr, array_type)
                    : llvm_utils_->get_array_size(ptr, array_type, arr_type, &asr_to_llvm_visitor_);
                for (auto* level = struct_sym; level; level = get_parent_struct(level)) {
                    if (invoke_user_finalizers_) {
                        call_final_procedure(select_final_procedure(level, rank),
                            ptr, arr_type, struct_sym, level);
                    }
                    if (has_finalizable_own_components(level)) {
                        free_array_structs(data, ASR::down_cast<ASR::StructType_t>(arr->m_type),
                            struct_sym, size, level);
                    }
                }
            }, [](){});
        }

        /// Calls the final subroutine `final_fn`, whose dummy argument is a
        /// scalar, for every element of the array `ptr`.
        void call_final_per_element(llvm::Function* const final_fn, llvm::Value* const ptr,
                ASR::ttype_t* const arr_type, ASR::Struct_t* const struct_sym) {
            ASR::Array_t* arr_t = ASR::down_cast<ASR::Array_t>(arr_type);
            llvm::Type* elem_llvm_type = get_llvm_type(arr_t->m_type, struct_sym);
            llvm::Type* arr_llvm_type = get_llvm_type(arr_type, struct_sym);
            llvm::Value* data_ptr = nullptr;
            if (arr_t->m_physical_type == ASR::array_physical_typeType::DescriptorArray) {
                data_ptr = llvm_utils_->CreateLoad2(elem_llvm_type->getPointerTo(),
                    llvm_utils_->create_gep2(arr_llvm_type, ptr, 0));
            } else {
                data_ptr = builder_->CreateBitCast(
                    ptr, elem_llvm_type->getPointerTo());
            }
            llvm::Value* array_size = arr_t->m_physical_type == ASR::DescriptorArray
                ? llvm_utils_->get_descriptor_array_size(ptr, arr_llvm_type)
                : llvm_utils_->get_array_size(ptr, arr_llvm_type, arr_type, &asr_to_llvm_visitor_);
            auto iter_type = llvm::Type::getInt64Ty(builder_->getContext());
            // Allocated in the entry block: DEALLOCATE can be inside a loop.
            auto* iter = llvm_utils_->CreateAlloca(iter_type, nullptr, "final_iter");
            builder_->CreateStore(
                llvm::ConstantInt::get(iter_type, -1, true), iter);
            auto cond_fn = [&]() {
                auto* loaded = builder_->CreateLoad(iter_type, iter);
                auto* next = builder_->CreateAdd(loaded,
                    llvm::ConstantInt::get(iter_type, 1));
                builder_->CreateStore(next, iter);
                return builder_->CreateICmpSLT(next, array_size);
            };
            auto body_fn = [&]() {
                auto* idx = builder_->CreateLoad(iter_type, iter);
                auto* elem = get_array_element(ptr, arr_type, struct_sym, data_ptr, idx);
                // The parent component is at the start of the element, so
                // a final subroutine of a parent type gets the element.
                builder_->CreateCall(final_fn, {builder_->CreateBitCast(elem,
                    final_fn->getFunctionType()->getParamType(0))});
            };
            llvm_utils_->create_loop("Final_array_elems", cond_fn, body_fn);
        }

        /**
         * Calls the final subroutine `final_fn`, whose dummy argument has the
         * rank of the array `ptr`, with the whole array.
         *
         * @param arr_type ASR array type of `ptr` (a fixed-size or descriptor array).
         * @param final_struct The type that `final_proc` is a final subroutine
         *        of. If it is an ancestor of `struct_sym`, the final subroutine
         *        gets the parent component of that type of the array: the
         *        parent components are not adjacent in memory, so they are
         *        copied to a temporary array for the call and back after it.
         */
        void call_array_final(llvm::Function* const final_fn, ASR::Function_t* const final_proc,
                llvm::Value* const ptr, ASR::ttype_t* const arr_type, ASR::Struct_t* const struct_sym,
                ASR::Struct_t* const final_struct);

        /**
         * The element `idx`, in array element order, of the array `ptr` of
         * type `arr_type` whose data is `data`. The elements of an array with
         * a descriptor, such as a section, need not be adjacent.
         */
        llvm::Value* get_array_element(llvm::Value* const ptr, ASR::ttype_t* const arr_type,
                ASR::Struct_t* const struct_sym, llvm::Value* const data, llvm::Value* const idx);

        void finalize_allocatable(llvm::Value* ptr, ASR::ttype_t* const t, ASR::Struct_t* const struct_sym,const bool in_struct){
            LCOMPILERS_ASSERT_MSG(ASRUtils::is_allocatable(t), "Must be allocatable.")
            auto const t_past = ASRUtils::type_get_past_allocatable(t);
            switch (t_past->type) {
                case ASR::StructType:
                case ASR::Array:{
                    std::string cache_key = get_type_key(t, struct_sym) + (in_struct ? "__in_struct":"");
                    if(is_cached(cache_key)) {
                        call_cached_finalizer(cache_key, {ptr});
                        return;
                    }
                    auto const checkPoint_BB = 
                    START_CACHE(cache_key, ptr);
                    check_if_allocated_then_finalize(ptr, t, struct_sym, [&]() {
                        if (ASR::is_a<ASR::StructType_t>(*t_past)
                                && !ASRUtils::is_class_type(t_past)) {
                            check_userDefinedFinalizer_then_finalize(
                                ptr, t_past, struct_sym, in_struct);
                        } else {
                            finalize(ptr, t_past, struct_sym, in_struct);
                        }
                        free_allocatable_ptr(ptr, t, struct_sym, in_struct);
                    });
                    END_CACHE(checkPoint_BB);
                }
                break;
                default:
                    finalize(ptr, t_past, struct_sym, in_struct);
                    free_allocatable_ptr(ptr, t, struct_sym, in_struct);
                break;
            }
        }

        void finalize_pointer(llvm::Value* ptr, ASR::ttype_t* const t, ASR::Struct_t* const struct_sym, bool in_struct){
            LCOMPILERS_ASSERT_MSG(ASRUtils::is_pointer(t), "Must be finalizable pointer.")
            auto const t_past = ASRUtils::type_get_past_pointer(t);
            switch (t_past->type) {
                case ASR::Array: {
                    // The data of a polymorphic pointer array descriptor is a
                    // {vptr, data*} wrapper that the pointer owns.
                    const bool class_descr_arr = ASRUtils::is_class_type(ASRUtils::extract_type(t_past))
                        && ASRUtils::is_array_physically_descriptor(t_past);
                    if(class_descr_arr) {
                        check_if_allocated_then_finalize(ptr, t, struct_sym, [&]() {
                            llvm::Value* const data_ptr = llvm_utils_->create_gep2(
                                get_llvm_type(t_past, struct_sym), ptr, 0);
                            llvm::Type* const wrapper_ptr_type =
                                llvm_utils_->getClassType(struct_sym, true);
                            llvm::Value* const wrapper =
                                builder_->CreateLoad(wrapper_ptr_type, data_ptr);
                            llvm_utils_->lfortran_free_nocheck(wrapper);
                            // A pointer local to a BLOCK or SELECT TYPE construct
                            // is finalized each time the construct completes, so
                            // leave it disassociated for the next execution.
                            builder_->CreateStore(llvm::ConstantPointerNull::get(
                                llvm::cast<llvm::PointerType>(wrapper_ptr_type)), data_ptr);
                        });
                    }
                    if(in_struct && ASRUtils::is_character(*t_past)
                            && ASRUtils::is_array_physically_descriptor(t_past)) {
                        // The pointer owns its string descriptor (not the data it points to).
                        llvm_utils_->create_if_else(builder_->CreateIsNotNull(ptr), [&]() {
                            llvm_utils_->lfortran_free_nocheck(llvm_utils_->CreateLoad2(
                                llvm_utils_->string_descriptor->getPointerTo(),
                                llvm_utils_->create_gep2(get_llvm_type(t_past, struct_sym), ptr, 0)));
                        }, [](){});
                    }
                    if(in_struct && !ASRUtils::is_array_physically_descriptor(t_past)) {
                        llvm_utils_->lfortran_free_nocheck(ptr);
                    }
                }
                break;
                case ASR::StructType:
                    if(ASRUtils::is_class_type(t_past)){
                        check_if_allocated_then_finalize(ptr, t, struct_sym, [this, ptr](){
                            llvm_utils_->lfortran_free_nocheck(ptr);
                        });
                    }
                break;
                default:
                    throw LCompilersException("Unhandled Case.");
            }
        }

        /// Frees pointer to allocatable type ( e.g `i32*`, `{i64, i8}*` )
        void free_allocatable_ptr(llvm::Value* const var_ptr, ASR::ttype_t* const t, ASR::Struct_t* const struct_sym, const bool in_struct){
            LCOMPILERS_ASSERT(ASRUtils::is_allocatable(t))
            auto const t_past = ASRUtils::type_get_past_allocatable_pointer(t);
            switch (t_past->type) {
                case(ASR::StructType) :  {
                    if (struct_sym != nullptr && ASRUtils::is_class_type(t_past)
                            && ASRUtils::is_unlimited_polymorphic_type(struct_sym)) {
                        // Unlimited polymorphic class payload is already finalized
                        // (and freed) in finalize_struct(). Keep only wrapper free
                        // below to avoid double-free.
                    } else if (struct_sym != nullptr && ASRUtils::is_class_type(t_past)
                            && !ASRUtils::is_unlimited_polymorphic_type(struct_sym)) {
                        // LLVM 15+ uses opaque pointers, so wrapper-vs-struct must
                        // be decided from the ASR class flag, not the LLVM pointer type.
                        // Use t_past (bare StructType) for GEP since var_ptr already
                        // points to the class wrapper struct {vtable*, struct*}.
                        llvm::Type* const derived_llvm_type = get_llvm_type(t_past, struct_sym);
                        auto const struct_ptr = llvm_utils_->CreateLoad2(
                            llvm_utils_->getStructType(struct_sym, llvm_utils_->module, true),
                            llvm_utils_->create_gep2(derived_llvm_type, var_ptr, 1));
                        check_if_allocated_then_finalize(struct_ptr, struct_sym->m_struct_signature, struct_sym,
                            [this, struct_ptr](){llvm_utils_->lfortran_free_nocheck(struct_ptr);});
                    } else if(ASRUtils::is_class_type(t_past)){ // {VTable*, struct*} -- Free struct
                        llvm::Type* const derived_llvm_type = get_llvm_type(t_past, struct_sym);
                        auto const struct_ptr = llvm_utils_->CreateLoad2(
                            llvm_utils_->getStructType(struct_sym, llvm_utils_->module, true),
                            llvm_utils_->create_gep2(derived_llvm_type, var_ptr, 1));
                        check_if_allocated_then_finalize(struct_ptr, struct_sym->m_struct_signature, struct_sym,
                            [this, struct_ptr](){llvm_utils_->lfortran_free_nocheck(struct_ptr);});
                    }
                    llvm_utils_->lfortran_free_nocheck(var_ptr);
                }
                break;
                case(ASR::Array) : {
                    // Free based on array physical type + in_struct or not.
                    auto const arr_physical_t = ASRUtils::extract_physical_type(t_past);
                    if (arr_physical_t == ASR::DescriptorArray && in_struct) {
                        // DescriptorArray is stored inline in the struct; only
                        // the heap-allocated string_descriptor (if any) needs freeing.
                        if (ASRUtils::extract_type(t_past)->type == ASR::String) {
                            auto* const arr_t = ASR::down_cast<ASR::Array_t>(t_past);
                            llvm::Type* const arr_llvm_t = get_llvm_type(t_past, struct_sym);
                            llvm::Type* const elem_llvm_t = get_llvm_type(arr_t->m_type, struct_sym);
                            auto* const data_ptr = builder_->CreateLoad(
                                elem_llvm_t->getPointerTo(),
                                llvm_utils_->create_gep2(arr_llvm_t, var_ptr, 0));
                            auto* const data_not_null = builder_->CreateICmpNE(
                                data_ptr,
                                llvm::ConstantPointerNull::get(
                                    llvm::cast<llvm::PointerType>(elem_llvm_t->getPointerTo())));
                            llvm_utils_->create_if_else(data_not_null,
                                [this, data_ptr]() { llvm_utils_->lfortran_free_nocheck(data_ptr); },
                                [](){});
                        }
                    } else if (arr_physical_t == ASR::PointerArray && in_struct) {
                        llvm_utils_->lfortran_free_nocheck(var_ptr);
                    }
                }
                break;
                case(ASR::Integer):
                case(ASR::Real):
                case(ASR::Complex):
                case(ASR::UnsignedInteger):
                case(ASR::Logical):
                case(ASR::List):
                case(ASR::Dict):
                case(ASR::Tuple):
                case(ASR::UnionType):
                case(ASR::Set):
                    llvm_utils_->lfortran_free_nocheck(var_ptr);
                break;
                case(ASR::FunctionType):
                case(ASR::CPtr):
                case(ASR::String):
                // Do nothing
                break;
                default: 
                    throw LCompilersException("Unhandled Type.");
            }

        }

        /// Dispatches to the correct finalizer based on type.
        void finalize_type(llvm::Value* const var_ptr, ASR::ttype_t* const t, ASR::Struct_t* const struct_sym){
            LCOMPILERS_ASSERT(!ASRUtils::is_allocatable_or_pointer(t))
            switch (t->type) {
                case(ASR::String):
                    finalize_string(var_ptr, t);
                break;
                case(ASR::Array) :  
                    finalize_array(var_ptr, t, struct_sym);
                break;
                case(ASR::StructType) :  
                    finalize_struct(var_ptr, t, struct_sym);
                break;
                case(ASR::List):
                    finalize_list(var_ptr, t, struct_sym);
                break;
                case(ASR::Dict):
                    finalize_dict(var_ptr, t, struct_sym);
                break;
                case(ASR::Tuple):
                    finalize_tuple(var_ptr, t, struct_sym);
                break;
                case(ASR::UnionType):
                    finalize_union(var_ptr, t, struct_sym);
                break;
                case(ASR::Set):
                    finalize_set(var_ptr, t, struct_sym);
                break;
                case(ASR::Integer):
                case(ASR::Real):
                case(ASR::Complex):
                case(ASR::UnsignedInteger):
                case(ASR::Logical):
                case(ASR::FunctionType):
                case(ASR::CPtr):
                // Pointers -- Do nothing
                break;
                default: 
                    throw LCompilersException("Unhandled Type. Could need finalizer");
            }

        }

        void finalize_string(llvm::Value* const str, ASR::ttype_t* const t){
            ASR::ttype_t* const  type_past = ASRUtils::type_get_past_allocatable_pointer(t);
            ASR::String_t* const str_t = ASR::down_cast<ASR::String_t>(type_past);

            verify(str, get_llvm_type(t, nullptr)->getPointerTo());
            
            /* Free */
            switch(str_t->m_physical_type){
                case ASR::DescriptorString: { // Operates on ` { i8*, i64 }* `
                    llvm::Value* const ptr_to_I8_ptr = llvm_utils_->create_gep2(llvm_utils_->string_descriptor, str, 0);
                    llvm_utils_->lfortran_free_nocheck(llvm_utils_->CreateLoad2(llvm_utils_->character_type, ptr_to_I8_ptr));
                break;
                }
                case ASR::CChar:{ // Operates on ` i8** `
                    llvm_utils_->lfortran_free_nocheck(llvm_utils_->CreateLoad2(llvm_utils_->character_type, str));
                break;
                }
                default:
                    throw LCompilersException("Unhandled");
                break;
            }
        }

        /**
         * @param arr llvm ptr to the array (descriptorArray, PointerArray, etc.)
         * @param t array ASR type
         * @param struct_sym if it's an array of struct. nullptr otherwise.
         */
        void finalize_array(llvm::Value* arr, ASR::ttype_t* const t, ASR::Struct_t* const struct_sym,
                bool elements_are_entities = false){
            auto *const arr_t            = ASR::down_cast<ASR::Array_t>(ASRUtils::type_get_past_allocatable_pointer(t));
            auto *const arr_llvm_t       = get_llvm_type(t, struct_sym);
            auto *const arrayType_llvm_t = get_llvm_type(arr_t->m_type, struct_sym);
            llvm::Type* array_data_ptr_type = arrayType_llvm_t->getPointerTo();
            auto  const array_size_lazy  = [&]() { 
                insert_BB_for_readability("Calculate_arraySize");
                return llvm_utils_->get_array_size(arr, get_llvm_type(t, struct_sym), t, &asr_to_llvm_visitor_);
            };

            switch(arr_t->m_physical_type){
                case ASR::DescriptorArray : { // e.g. `{ {i32, i64*}*, i32, %dimension_descriptor*, i1, i32 }`
                    std::string const cache_key = "descriptorArray_"+get_type_key(t, struct_sym)
                        + (elements_are_entities ? "__element_entities" : "");
                    if(is_cached(cache_key)){
                        call_cached_finalizer(cache_key, {arr});
                        return;
                    }
                    auto const checkpoint_BB =
                    START_CACHE(cache_key, arr);
                    verify(arr, get_llvm_type(&arr_t->base, struct_sym)->getPointerTo());
                    auto const data = builder_->CreateLoad(array_data_ptr_type, 
                                                            llvm_utils_->create_gep2(arr_llvm_t, arr, 0));
                    // The finalizer is cached per rank and element type and
                    // reused for every descriptor array of that type, so the
                    // size must come from the descriptor, never from the
                    // (possibly constant) shape of the array it is emitted for.
                    auto const descriptor_size_lazy = [&]() {
                        insert_BB_for_readability("Calculate_arraySize");
                        return llvm_utils_->get_descriptor_array_size(arr, arr_llvm_t);
                    };
                    if (arr_t->m_type->type == ASR::StructType
                            && !ASRUtils::is_class_type(arr_t->m_type)) {
                        finalize_array_entity(arr, &arr_t->base, struct_sym,
                            elements_are_entities ? 0 : arr_t->n_dims);
                    } else if(arr_t->m_type->type == ASR::StructType){
                        check_if_allocated_then_finalize(data, arr_t->m_type, struct_sym,[&](){
                            free_array_data(data, arr_t->m_type, struct_sym, descriptor_size_lazy);});
                    } else if(arr_t->m_type->type == ASR::String) {
                        llvm_utils_->create_if_else(builder_->CreateIsNotNull(data), [&]() {
                            free_array_data(data, arr_t->m_type, struct_sym, descriptor_size_lazy);
                        }, [](){});
                    } else {
                        free_array_data(data, arr_t->m_type, struct_sym, descriptor_size_lazy);
                    }

                    free_array_ptr_to_consecutive_data(data, arr_t->m_type);
                    END_CACHE(checkpoint_BB);
                break;
                }
                case ASR::PointerArray :{
                    auto const llvm_type_verify_against = ASRUtils::is_array_of_strings(&arr_t->base) ? 
                                                          get_llvm_type(&arr_t->base, struct_sym)->getPointerTo() :
                                                          get_llvm_type(&arr_t->base, struct_sym);
                    verify(arr, llvm_type_verify_against);
                    auto const data = arr;
                    if (arr_t->m_type->type == ASR::StructType
                            && !ASRUtils::is_class_type(arr_t->m_type)) {
                        finalize_array_entity(arr, &arr_t->base, struct_sym,
                            elements_are_entities ? 0 : arr_t->n_dims);
                    } else {
                        free_array_data(data, arr_t->m_type, struct_sym, array_size_lazy);
                    }
                    free_array_ptr_to_consecutive_data(data, arr_t->m_type);
                    break;
                }
                case ASR::SIMDArray :
                case ASR::FixedSizeArray :{
                    verify(arr, get_llvm_type(&arr_t->base, struct_sym)->getPointerTo());
                    auto const data = builder_->CreateBitCast(arr, array_data_ptr_type);
                    if (arr_t->m_type->type == ASR::StructType
                            && !ASRUtils::is_class_type(arr_t->m_type)) {
                        finalize_array_entity(arr, &arr_t->base, struct_sym,
                            elements_are_entities ? 0 : arr_t->n_dims);
                    } else {
                        free_array_data(data, arr_t->m_type, struct_sym, array_size_lazy);
                    }
                }
                break;
                default :
                    throw LCompilersException("NOT HANDLED : Handle this case!");
                break;
            }
        }

        void finalize_scalar(llvm::Value* const ptr, ASR::ttype_t* const t, ASR::Struct_t* const struct_sym){
            // Do nothing -- Scalars don't have internals to be finalized.
            (void)ptr; (void)t; (void) struct_sym;
        }

        /**
         * @param array_element The struct is an element of an array that is
         * being finalized, rather than a scalar entity of its own. The parent
         * component of an array is itself an array (F2018 7.5.6.2 step 3),
         * whose ordered phases finalize_array_entity() handles, so no
         * final subroutine of a parent type is called for the element here.
         */
        void finalize_struct(llvm::Value* ptr, ASR::ttype_t* const t, ASR::Struct_t* const struct_sym,
                const bool array_element = false){
            verify(ptr, get_llvm_type(t, struct_sym)->getPointerTo());
            const std::string cache_key = get_type_key(t, struct_sym)
                + (array_element ? "__array_element" : "");
            if(is_cached(cache_key)){
                builder_->CreateCall(cached_finalizer(cache_key), {ptr});
                return;
            }
            const auto checkPoint_BB = 
            START_CACHE(cache_key, ptr);

            if (ASRUtils::is_class_type(t) && ASRUtils::is_unlimited_polymorphic_type(struct_sym)) {
                // Call finalizer from VTable
                llvm::Type* const uPoly_llvm_t = get_llvm_type(t, struct_sym);
                llvm::FunctionType* const finalizer_fn_type = llvm::FunctionType::get(
                    llvm::Type::getVoidTy(builder_->getContext()), {llvm_utils_->i8_ptr}, false);
                llvm::Value* const dispatch_table = llvm_utils_->CreateLoad2(llvm_utils_->vptr_type,
                                                llvm_utils_->create_gep2(uPoly_llvm_t, ptr, 0));
                
                check_if_allocated_then_finalize(dispatch_table, llvm_utils_->vptr_type,[&](){
                    llvm::FunctionType const *fnTy = llvm::FunctionType::get(llvm::Type::getInt32Ty(builder_->getContext()), {}, true);
                    llvm::Value* const finalizer_fn_i8ptr = llvm_utils_->CreateLoad2(
                                                        llvm::Type::getInt8Ty(builder_->getContext())->getPointerTo(),
                                                        llvm_utils_->CreateInBoundsGEP2(fnTy->getPointerTo(), dispatch_table, 
                                                            {llvm::ConstantInt::get(llvm::Type::getInt32Ty(builder_->getContext()), vtable_finalizer_slot(), false)}));
                    llvm::Value* const finalizer_fn = builder_->CreateBitCast(finalizer_fn_i8ptr, finalizer_fn_type->getPointerTo());

                    llvm::Value* const data = llvm_utils_->CreateLoad2(llvm::Type::getInt8Ty(builder_->getContext())->getPointerTo(),
                                    llvm_utils_->create_gep2(uPoly_llvm_t, ptr, 1));
                    builder_->CreateCall(finalizer_fn_type, finalizer_fn, {data});
                });
                llvm::Value* const data = llvm_utils_->CreateLoad2(llvm::Type::getInt8Ty(builder_->getContext())->getPointerTo(),
                                    llvm_utils_->create_gep2(uPoly_llvm_t, ptr, 1));
                llvm_utils_->lfortran_free_nocheck(data);
                END_CACHE(checkPoint_BB); // TODO : Clean things up (use only signel END_CACHE call in this function)
                return;
            } 

            if (ASRUtils::is_class_type(t) && !ASRUtils::is_unlimited_polymorphic_type(struct_sym)) {
                // Using vptr for finalisation.
                llvm::Type* const class_llvm_t = get_llvm_type(t, struct_sym);
                llvm::FunctionType* const finalizer_fn_type = llvm::FunctionType::get(
                    llvm::Type::getVoidTy(builder_->getContext()), {llvm_utils_->i8_ptr}, false);
                llvm::Value* const dispatch_table = llvm_utils_->CreateLoad2(
                    llvm_utils_->vptr_type,
                    llvm_utils_->create_gep2(class_llvm_t, ptr, 0));
                llvm::Type* const data_ptr_type =
                    llvm_utils_->getStructType(struct_sym, llvm_utils_->module, true)->getPointerTo();
                llvm::Value* const data_typed = llvm_utils_->CreateLoad2(
                    data_ptr_type,
                    llvm_utils_->create_gep2(class_llvm_t, ptr, 1));
                llvm::Value* const data = builder_->CreateBitCast(data_typed, llvm_utils_->i8_ptr);
                check_if_allocated_then_finalize(dispatch_table, llvm_utils_->vptr_type, [&]() {
                    llvm::FunctionType const *fnTy = llvm::FunctionType::get(
                        llvm::Type::getInt32Ty(builder_->getContext()), {}, true);
                    llvm::Value* const finalizer_fn_i8ptr = llvm_utils_->CreateLoad2(
                        llvm::Type::getInt8Ty(builder_->getContext())->getPointerTo(),
                        llvm_utils_->CreateInBoundsGEP2(fnTy->getPointerTo(), dispatch_table,
                            {llvm::ConstantInt::get(llvm::Type::getInt32Ty(builder_->getContext()), vtable_finalizer_slot(), false)}));
                    llvm::Value* const finalizer_fn = builder_->CreateBitCast(
                        finalizer_fn_i8ptr, finalizer_fn_type->getPointerTo());
                    check_if_allocated_then_finalize(data, llvm_utils_->i8_ptr, [&]() {
                        builder_->CreateCall(finalizer_fn_type, finalizer_fn, {data});
                    });
                });
                END_CACHE(checkPoint_BB);
                return;
            }

            if (ASRUtils::is_class_type(t)) {
                // Guard: if the inner struct pointer is null (e.g. class wrapper
                // was only default-initialized for an absent optional argument),
                // skip member finalization to avoid dereferencing a null pointer.
                llvm::BasicBlock* finalize_bb = llvm::BasicBlock::Create(
                    builder_->getContext(), "class_ptr_valid",
                    builder_->GetInsertBlock()->getParent());
                llvm::BasicBlock* ret_bb = llvm::BasicBlock::Create(
                    builder_->getContext(), "class_ptr_null",
                    builder_->GetInsertBlock()->getParent());
                llvm::Value* is_null = builder_->CreateICmpEQ(ptr,
                    llvm::ConstantPointerNull::get(
                        llvm::cast<llvm::PointerType>(ptr->getType())));
                builder_->CreateCondBr(is_null, ret_bb, finalize_bb);
                builder_->SetInsertPoint(ret_bb);
                builder_->CreateRetVoid();
                builder_->SetInsertPoint(finalize_bb);
            }

            finalize_struct_components(ptr, struct_sym);

            // Finalize Parent (F2018 7.5.6.2 step 3): the parent component is
            // finalized as an entity of the parent type, which starts with
            // the final subroutine of the parent type.
            if(struct_sym->m_parent){
                ASR::Struct_t* const parent_struct = get_parent_struct(struct_sym);
                if(is_finalizable_type(parent_struct->m_struct_signature, parent_struct, false)) {
                    insert_BB_for_readability((std::string("Finalize_parent_struct_\"") + parent_struct->m_name + "\"").c_str());
                    llvm::Value* const parent_ptr = llvm_utils_->create_gep2(
                        llvm_utils_->getStructType(struct_sym, llvm_utils_->module), ptr, 0);
                    if (!array_element) {
                        call_scalar_final_procedure(parent_ptr, parent_struct);
                    }
                    finalize_struct(parent_ptr, parent_struct->m_struct_signature, parent_struct, array_element);
                }
                /// Parent is inlined -- Not allocated separately.
            }
            END_CACHE(checkPoint_BB);
        }

        bool has_finalizable_own_components(ASR::Struct_t* const struct_sym) {
            bool is_bindc = (struct_sym->m_abi == ASR::abiType::BindC) || struct_sym->m_is_sequence;
            for (int i = 0; i < (int)struct_sym->n_members; i++) {
                auto const member_variable = ASR::down_cast<ASR::Variable_t>(
                    struct_sym->m_symtab->get_symbol(struct_sym->m_members[i]));
                if (is_bindc &&
                    !ASR::is_a<ASR::Allocatable_t>(*member_variable->m_type) &&
                    ASR::is_a<ASR::String_t>(*ASRUtils::type_get_past_array(member_variable->m_type))) {
                    continue;
                }
                if (is_finalizable_type(member_variable->m_type, struct_sym, true)) {
                    return true;
                }
            }
            return false;
        }

        void finalize_struct_components(llvm::Value* const ptr, ASR::Struct_t* const struct_sym) {
            bool is_bindc = (struct_sym->m_abi == ASR::abiType::BindC) || struct_sym->m_is_sequence;
            for (int i = 0; i < (int)struct_sym->n_members; i++){
                auto const member_variable =  ASR::down_cast<ASR::Variable_t>(struct_sym->m_symtab->get_symbol(struct_sym->m_members[i]));
                // bind(C)/SEQUENCE: non-pointer character members are inline, nothing to free
                if(is_bindc &&
                   !ASR::is_a<ASR::Allocatable_t>(*member_variable->m_type) &&
                   ASR::is_a<ASR::String_t>(*ASRUtils::type_get_past_array(member_variable->m_type))) { continue; }
                if(!is_finalizable_type(member_variable->m_type, struct_sym, true)){continue;} 


                auto const BB_str_label = std::string("Finalize_struct_") + struct_sym->m_name + "'s_"
                                        + member_variable->m_name +"_member";
                insert_BB_for_readability(BB_str_label.c_str());

                llvm::Value* const member_ptr = get_ptr_to_struct_variable_member(ptr, struct_sym, i);
                auto const member_asr_type = member_variable->m_type;
                auto* member_struct_sym = get_struct_sym(member_variable);
                check_userDefinedFinalizer_then_finalize(member_ptr, member_asr_type, member_struct_sym, true);
            }
        }

        void finalize_list(llvm::Value* const ptr, ASR::ttype_t* const t, ASR::Struct_t* const struct_sym){
            ASR::List_t* list_t = ASR::down_cast<ASR::List_t>(
                ASRUtils::type_get_past_allocatable_pointer(t));
            llvm::Type* list_llvm_type = get_llvm_type(t, struct_sym);
            ASR::ttype_t* elem_type = list_t->m_type;

            // If elements themselves own heap resources, finalize each before
            // freeing the outer data buffer.
            bool elem_finalizable = is_finalizable_type(elem_type, nullptr, false);

            if (elem_finalizable) {
                llvm::Type* elem_llvm_type = get_llvm_type(elem_type, nullptr);
                // end_point = number of live elements (field 0)
                llvm::Value* end_point = llvm_utils_->CreateLoad2(
                    llvm::Type::getInt32Ty(builder_->getContext()),
                    llvm_utils_->create_gep2(list_llvm_type, ptr, 0));
                // data pointer (field 2)
                llvm::Value* data = llvm_utils_->CreateLoad2(
                    elem_llvm_type->getPointerTo(),
                    llvm_utils_->create_gep2(list_llvm_type, ptr, 2));

                auto iter_type = llvm::Type::getInt32Ty(builder_->getContext());
                auto* iter = builder_->CreateAlloca(iter_type, nullptr, "list_fin_iter");
                builder_->CreateStore(
                    llvm::ConstantInt::get(iter_type, uint64_t(-1), true), iter);

                auto cond_fn = [&]() -> llvm::Value* {
                    auto* loaded = builder_->CreateLoad(iter_type, iter);
                    auto* next = builder_->CreateAdd(loaded,
                        llvm::ConstantInt::get(iter_type, 1));
                    builder_->CreateStore(next, iter);
                    return builder_->CreateICmpSLT(next, end_point);
                };
                auto body_fn = [&]() {
                    auto* idx = builder_->CreateLoad(iter_type, iter);
                    auto* elem = llvm_utils_->create_ptr_gep2(
                        elem_llvm_type, data, idx);
                    finalize(elem, elem_type, nullptr, false);
                };
                llvm_utils_->create_loop("finalize_list_elems", cond_fn, body_fn);
            }

            // List struct layout: { i32 end_point, i32 capacity, T* data }
            llvm::Value* data_ptr_field = llvm_utils_->create_gep2(list_llvm_type, ptr, 2);
            llvm::Value* data_ptr = llvm_utils_->CreateLoad2(
                list_llvm_type->getStructElementType(2), data_ptr_field);
            llvm_utils_->lfortran_free(data_ptr);
        }

        void finalize_dict(llvm::Value* const ptr, ASR::ttype_t* const t, ASR::Struct_t* const struct_sym){
            (void)struct_sym;
            ASR::Dict_t* dict_t = ASR::down_cast<ASR::Dict_t>(
                ASRUtils::type_get_past_allocatable_pointer(t));
            llvm::Type* dict_llvm_type = get_llvm_type(t, nullptr);

            bool use_separate_chaining = ASRUtils::is_allocatable_descriptor_string(dict_t->m_key_type);
            bool key_finalizable = is_finalizable_type(dict_t->m_key_type, nullptr, false);
            bool val_finalizable = is_finalizable_type(dict_t->m_value_type, nullptr, false);

            if (use_separate_chaining) {
                // SC layout: {i32 occupancy, i32 num_buckets_filled, i32 capacity,
                //             key_value_pair* key_value_pairs, i8* key_mask, i1 rehash_flag}

                if (key_finalizable || val_finalizable) {
                    llvm::Type* kvp_ptr_type = dict_llvm_type->getStructElementType(3);
                    llvm::Type* kvp_type = llvm_utils_->get_dict_sc_kvp_type(
                        dict_t->m_key_type, dict_t->m_value_type);
                    auto i32_type = llvm::Type::getInt32Ty(builder_->getContext());
                    auto i8_type = llvm::Type::getInt8Ty(builder_->getContext());

                    llvm::Value* capacity = llvm_utils_->CreateLoad2(i32_type,
                        llvm_utils_->create_gep2(dict_llvm_type, ptr, 2));
                    llvm::Value* kvp_arr = llvm_utils_->CreateLoad2(kvp_ptr_type,
                        llvm_utils_->create_gep2(dict_llvm_type, ptr, 3));
                    llvm::Value* key_mask = llvm_utils_->CreateLoad2(
                        llvm_utils_->character_type,
                        llvm_utils_->create_gep2(dict_llvm_type, ptr, 4));

                    auto* iter = builder_->CreateAlloca(i32_type, nullptr, "dict_sc_fin_i");
                    builder_->CreateStore(
                        llvm::ConstantInt::get(i32_type, uint64_t(-1), true), iter);

                    llvm_utils_->create_loop("finalize_dict_sc",
                        [&]() -> llvm::Value* {
                            auto* loaded = builder_->CreateLoad(i32_type, iter);
                            auto* next = builder_->CreateAdd(loaded,
                                llvm::ConstantInt::get(i32_type, 1));
                            builder_->CreateStore(next, iter);
                            return builder_->CreateICmpSLT(next, capacity);
                        },
                        [&]() {
                            auto* idx = builder_->CreateLoad(i32_type, iter);
                            auto* mask_val = llvm_utils_->CreateLoad2(i8_type,
                                llvm_utils_->create_ptr_gep2(i8_type, key_mask, idx));
                            auto* is_occupied = builder_->CreateICmpEQ(mask_val,
                                llvm::ConstantInt::get(i8_type, 1));

                            llvm_utils_->create_if_else(is_occupied, [&]() {
                                auto* entry = llvm_utils_->create_ptr_gep2(kvp_type, kvp_arr, idx);
                                if (key_finalizable) {
                                    finalize(llvm_utils_->create_gep2(kvp_type, entry, 0),
                                             dict_t->m_key_type, nullptr, false);
                                }
                                if (val_finalizable) {
                                    finalize(llvm_utils_->create_gep2(kvp_type, entry, 1),
                                             dict_t->m_value_type, nullptr, false);
                                }
                                // Walk chain to finalize elements in chain nodes
                                auto* chain_itr = builder_->CreateAlloca(
                                    llvm_utils_->character_type, nullptr, "chain_itr");
                                builder_->CreateStore(
                                    llvm_utils_->CreateLoad2(llvm_utils_->character_type,
                                        llvm_utils_->create_gep2(kvp_type, entry, 2)),
                                    chain_itr);
                                llvm_utils_->create_loop("finalize_dict_chain",
                                    [&]() -> llvm::Value* {
                                        return builder_->CreateICmpNE(
                                            builder_->CreateLoad(llvm_utils_->character_type, chain_itr),
                                            llvm::ConstantPointerNull::get(
                                                llvm::cast<llvm::PointerType>(llvm_utils_->character_type)));
                                    },
                                    [&]() {
                                        auto* node_raw = builder_->CreateLoad(
                                            llvm_utils_->character_type, chain_itr);
                                        auto* node = builder_->CreateBitCast(
                                            node_raw, kvp_type->getPointerTo());
                                        if (key_finalizable) {
                                            finalize(llvm_utils_->create_gep2(kvp_type, node, 0),
                                                     dict_t->m_key_type, nullptr, false);
                                        }
                                        if (val_finalizable) {
                                            finalize(llvm_utils_->create_gep2(kvp_type, node, 1),
                                                     dict_t->m_value_type, nullptr, false);
                                        }
                                        builder_->CreateStore(
                                            llvm_utils_->CreateLoad2(llvm_utils_->character_type,
                                                llvm_utils_->create_gep2(kvp_type, node, 2)),
                                            chain_itr);
                                    });
                            }, [](){});
                        });
                }

                // Free key_value_pairs (field 3)
                llvm::Value* kvp_field = llvm_utils_->create_gep2(dict_llvm_type, ptr, 3);
                llvm::Value* kvp_ptr = llvm_utils_->CreateLoad2(
                    dict_llvm_type->getStructElementType(3), kvp_field);
                llvm_utils_->lfortran_free(kvp_ptr);

                // Free key_mask (field 4)
                llvm::Value* mask_field = llvm_utils_->create_gep2(dict_llvm_type, ptr, 4);
                llvm::Value* mask_ptr = llvm_utils_->CreateLoad2(
                    llvm_utils_->character_type, mask_field);
                llvm_utils_->lfortran_free(mask_ptr);
            } else {
                // LP layout: {i32 occupancy, list key_list, list value_list, i8* key_mask}
                // list = {i32 end_point, i32 capacity, T* data}

                if (key_finalizable || val_finalizable) {
                    llvm::Type* kl_type = dict_llvm_type->getStructElementType(1);
                    llvm::Type* vl_type = dict_llvm_type->getStructElementType(2);
                    llvm::Type* key_elem_type = get_llvm_type(dict_t->m_key_type, nullptr);
                    llvm::Type* val_elem_type = get_llvm_type(dict_t->m_value_type, nullptr);
                    auto i32_type = llvm::Type::getInt32Ty(builder_->getContext());
                    auto i8_type = llvm::Type::getInt8Ty(builder_->getContext());

                    llvm::Value* kl = llvm_utils_->create_gep2(dict_llvm_type, ptr, 1);
                    llvm::Value* capacity = llvm_utils_->CreateLoad2(i32_type,
                        llvm_utils_->create_gep2(kl_type, kl, 1));
                    llvm::Value* key_data = llvm_utils_->CreateLoad2(
                        kl_type->getStructElementType(2),
                        llvm_utils_->create_gep2(kl_type, kl, 2));
                    llvm::Value* vl = llvm_utils_->create_gep2(dict_llvm_type, ptr, 2);
                    llvm::Value* val_data = llvm_utils_->CreateLoad2(
                        vl_type->getStructElementType(2),
                        llvm_utils_->create_gep2(vl_type, vl, 2));
                    llvm::Value* key_mask = llvm_utils_->CreateLoad2(
                        llvm_utils_->character_type,
                        llvm_utils_->create_gep2(dict_llvm_type, ptr, 3));

                    auto* iter = builder_->CreateAlloca(i32_type, nullptr, "dict_lp_fin_i");
                    builder_->CreateStore(
                        llvm::ConstantInt::get(i32_type, uint64_t(-1), true), iter);

                    llvm_utils_->create_loop("finalize_dict_lp",
                        [&]() -> llvm::Value* {
                            auto* loaded = builder_->CreateLoad(i32_type, iter);
                            auto* next = builder_->CreateAdd(loaded,
                                llvm::ConstantInt::get(i32_type, 1));
                            builder_->CreateStore(next, iter);
                            return builder_->CreateICmpSLT(next, capacity);
                        },
                        [&]() {
                            auto* idx = builder_->CreateLoad(i32_type, iter);
                            auto* mask_val = llvm_utils_->CreateLoad2(i8_type,
                                llvm_utils_->create_ptr_gep2(i8_type, key_mask, idx));
                            auto* is_occupied = builder_->CreateAnd(
                                builder_->CreateICmpNE(mask_val, llvm::ConstantInt::get(i8_type, 0)),
                                builder_->CreateICmpNE(mask_val, llvm::ConstantInt::get(i8_type, 3)));

                            llvm_utils_->create_if_else(is_occupied, [&]() {
                                if (key_finalizable) {
                                    finalize(llvm_utils_->create_ptr_gep2(
                                        key_elem_type, key_data, idx),
                                        dict_t->m_key_type, nullptr, false);
                                }
                                if (val_finalizable) {
                                    finalize(llvm_utils_->create_ptr_gep2(
                                        val_elem_type, val_data, idx),
                                        dict_t->m_value_type, nullptr, false);
                                }
                            }, [](){});
                        });
                }

                // Free key_list.data (field 1, sub-field 2)
                llvm::Value* key_list = llvm_utils_->create_gep2(dict_llvm_type, ptr, 1);
                llvm::Type* key_list_type = dict_llvm_type->getStructElementType(1);
                llvm::Value* key_data_field = llvm_utils_->create_gep2(key_list_type, key_list, 2);
                llvm::Value* key_data = llvm_utils_->CreateLoad2(
                    key_list_type->getStructElementType(2), key_data_field);
                llvm_utils_->lfortran_free(key_data);

                // Free value_list.data (field 2, sub-field 2)
                llvm::Value* value_list = llvm_utils_->create_gep2(dict_llvm_type, ptr, 2);
                llvm::Type* value_list_type = dict_llvm_type->getStructElementType(2);
                llvm::Value* value_data_field = llvm_utils_->create_gep2(value_list_type, value_list, 2);
                llvm::Value* value_data = llvm_utils_->CreateLoad2(
                    value_list_type->getStructElementType(2), value_data_field);
                llvm_utils_->lfortran_free(value_data);

                // Free key_mask (field 3)
                llvm::Value* mask_field = llvm_utils_->create_gep2(dict_llvm_type, ptr, 3);
                llvm::Value* mask_ptr = llvm_utils_->CreateLoad2(
                    llvm_utils_->character_type, mask_field);
                llvm_utils_->lfortran_free(mask_ptr);
            }
        }
        
        void finalize_set(llvm::Value* const ptr, ASR::ttype_t* const t, ASR::Struct_t* const struct_sym){
            (void)struct_sym;
            ASR::Set_t* set_t = ASR::down_cast<ASR::Set_t>(
                ASRUtils::type_get_past_allocatable_pointer(t));
            (void)set_t;
            llvm::Type* set_llvm_type = get_llvm_type(t, nullptr);

            // Linear probing set layout: {i32 occupancy, list el_list, i8* el_mask}
            // list layout: {i32 end_point, i32 capacity, T* data}

            // Free the list's data pointer (field 1 of set = el_list, field 2 of list = data*)
            llvm::Value* el_list = llvm_utils_->create_gep2(set_llvm_type, ptr, 1);
            llvm::Type* list_llvm_type = set_llvm_type->getStructElementType(1);
            llvm::Value* data_ptr_field = llvm_utils_->create_gep2(list_llvm_type, el_list, 2);
            llvm::Value* data_ptr = llvm_utils_->CreateLoad2(
                list_llvm_type->getStructElementType(2), data_ptr_field);
            llvm_utils_->lfortran_free(data_ptr);

            // Free the mask (field 2 of set = el_mask)
            llvm::Value* mask_field = llvm_utils_->create_gep2(set_llvm_type, ptr, 2);
            llvm::Value* mask_ptr = llvm_utils_->CreateLoad2(
                llvm_utils_->character_type, mask_field);
            llvm_utils_->lfortran_free(mask_ptr);
        }

        void finalize_tuple(llvm::Value* const ptr, ASR::ttype_t* const t, ASR::Struct_t* const struct_sym){
            (void)struct_sym;
            ASR::Tuple_t* tuple_t = ASR::down_cast<ASR::Tuple_t>(
                ASRUtils::type_get_past_allocatable_pointer(t));
            llvm::Type* tuple_llvm_type = get_llvm_type(t, nullptr);
            for (size_t i = 0; i < tuple_t->n_type; i++) {
                ASR::ttype_t* elem_type = tuple_t->m_type[i];
                if (is_finalizable_type(elem_type, nullptr, false)) {
                    llvm::Value* elem_ptr = llvm_utils_->create_gep2(
                        tuple_llvm_type, ptr, checked_integer_cast<int>(i));
                    finalize(elem_ptr, elem_type, nullptr, false);
                }
            }
        }

        void finalize_union(llvm::Value* const ptr, ASR::ttype_t* const t, ASR::Struct_t* const struct_sym){
            // >>>>> TO DO <<<<<
            // Verify
            // Loop on union -- Create a function to finalize each element within (more like a struct).
            // Free the ptr holding the consecutive data.
            (void)ptr; (void)t; (void) struct_sym;
        }
        
/*>>>>>>>>>>>>>>>>>>>>> Array Finalization Utilities <<<<<<<<<<<<<<<<<<<<<<< */

        /**
         * @brief Finalize all elements of a class(*) (unlimited polymorphic) array.
         * @details ONE-wrapper layout: data_ptr -> wrapper {vptr, payload*} where
         *          payload is a contiguous buffer of array_size elements. Loops over
         *          all elements, calling the vtable finalize function on each, then
         *          frees the payload and nulls the payload pointer.
         *
         * @param data_ptr   pointer to the class(*) wrapper {vptr, i8* payload}
         * @param struct_t   ASR StructType for the unlimited polymorphic type
         * @param struct_sym the Struct_t symbol
         * @param array_size number of elements in the array
         */
        void finalize_upoly_array_elements(llvm::Value* const data_ptr,
                ASR::StructType_t* const struct_t, ASR::Struct_t* const struct_sym,
                llvm::Value* array_size) {
            llvm::Type* const wrapper_type_llvm = get_llvm_type(&struct_t->base, struct_sym);
            llvm::Value* const vptr = llvm_utils_->CreateLoad2(
                llvm_utils_->vptr_type,
                llvm_utils_->create_gep2(wrapper_type_llvm, data_ptr, 0));
            llvm::Value* const payload_ref = llvm_utils_->create_gep2(wrapper_type_llvm, data_ptr, 1);
            llvm::Value* const payload_ptr = llvm_utils_->CreateLoad2(llvm_utils_->i8_ptr, payload_ref);
            llvm::Value* const payload_not_null = builder_->CreateICmpNE(
                payload_ptr, llvm::ConstantPointerNull::get(llvm_utils_->i8_ptr));
            llvm_utils_->create_if_else(payload_not_null, [&]() {
                llvm::Value* const elem_size = llvm_utils_->get_class_type_size_from_vptr(vptr);
                llvm::FunctionType* const finalizer_fn_type = llvm::FunctionType::get(
                    llvm::Type::getVoidTy(builder_->getContext()), {llvm_utils_->i8_ptr}, false);
                llvm::FunctionType const *fnTy = llvm::FunctionType::get(
                    llvm::Type::getInt32Ty(builder_->getContext()), {}, true);
                llvm::Value* const finalizer_fn_i8ptr = llvm_utils_->CreateLoad2(
                    llvm_utils_->i8_ptr,
                    llvm_utils_->CreateInBoundsGEP2(fnTy->getPointerTo(), vptr,
                        {llvm::ConstantInt::get(llvm::Type::getInt32Ty(builder_->getContext()), vtable_finalizer_slot(), false)}));
                llvm::Value* const finalizer_fn = builder_->CreateBitCast(
                    finalizer_fn_i8ptr, finalizer_fn_type->getPointerTo());

                auto const iter_type = llvm::Type::getInt64Ty(builder_->getContext());
                auto const iter = llvm_utils_->CreateAlloca(iter_type, nullptr, "upoly_arr_iter");
                builder_->CreateStore(llvm::ConstantInt::get(iter_type, -1, true), iter);

                auto const cond_fn = [&]() {
                    auto const loaded = builder_->CreateLoad(iter_type, iter);
                    auto const incremented = builder_->CreateAdd(
                        loaded, llvm::ConstantInt::get(iter_type, 1));
                    builder_->CreateStore(incremented, iter);
                    return builder_->CreateICmpSLT(incremented, array_size);
                };
                auto const body_fn = [&]() {
                    auto const loaded = builder_->CreateLoad(iter_type, iter);
                    auto const byte_offset = builder_->CreateMul(loaded, elem_size);
                    auto const elem_ptr = builder_->CreateGEP(
                        llvm::Type::getInt8Ty(builder_->getContext()), payload_ptr, byte_offset);
                    builder_->CreateCall(finalizer_fn_type, finalizer_fn, {elem_ptr});
                };
                llvm_utils_->create_loop("Finalize_upoly_array_elements", cond_fn, body_fn);

                llvm_utils_->lfortran_free_nocheck(payload_ptr);
                builder_->CreateStore(
                    llvm::ConstantPointerNull::get(llvm_utils_->i8_ptr), payload_ref);
            }, [](){});
        }

        /**
         * @brief Handles the process of freeing each and every struct in an array.
         * @details Create a loop on `array_size` to fetch each struct, then call finalize_struct on it.
         *          It also handles the special memory allocation of Class type.
         *
         * @param data_ptr   should be a pointer to array's data (e.g. `{i32, i64}*`)
         * @param struct_t   should be the underlying ASR struct type of the array.
         * @param struct_sym current struct_sym if the array is of struct type.
         * @param array_size is the size of the array.
         * @param component_level Finalize only this level's own components.
         *
         */ 
        void free_array_structs(llvm::Value* const data_ptr, ASR::StructType_t* const struct_t, ASR::Struct_t* const struct_sym,
                llvm::Value* array_size, ASR::Struct_t* component_level = nullptr){
            auto const iter_llvm_type =llvm::Type::getInt64Ty(builder_->getContext());
            auto const iter = llvm_utils_->CreateAlloca(iter_llvm_type, nullptr, "arrSize_iter");
            builder_->CreateStore(llvm::ConstantInt::get(iter_llvm_type, -1 , true), iter);

            auto const cond_fn = [&](){ // while(++arrSize_iter < array_size)
                auto const loaded_iter = builder_->CreateLoad(iter_llvm_type, iter);
                auto const loaded_iter_incr = builder_->CreateAdd(loaded_iter, llvm::ConstantInt::get(iter_llvm_type, 1)); // arrSize_iter + 1
                builder_->CreateStore(loaded_iter_incr, iter);
                return builder_->CreateICmpSLT(loaded_iter_incr, array_size);
            };

            bool is_class_type = ASRUtils::non_unlimited_polymorphic_class(&struct_t->base);
            bool is_unlimited_polymorphic_class =
                ASRUtils::is_unlimited_polymorphic_type(&struct_t->base);
            LCOMPILERS_ASSERT(!component_level || (!is_class_type && !is_unlimited_polymorphic_class));

            if (is_unlimited_polymorphic_class) {
                finalize_upoly_array_elements(data_ptr, struct_t, struct_sym, array_size);
                return;
            }
            
            auto const body_fn = [&]() -> void {
                auto const loaded_iter = builder_->CreateLoad(iter_llvm_type, iter);
                llvm::Value* struct_element = nullptr;
                
                if (is_class_type) {
                    // For class arrays: ONE wrapper with data_ptr pointing to array of underlying structs
                    struct_element = llvm_utils_->get_class_element_from_array(struct_sym, struct_t, data_ptr, loaded_iter);
                } else {
                    auto const struct_type_llvm = get_llvm_type(&struct_t->base, struct_sym);
                    struct_element = llvm_utils_->create_ptr_gep2(struct_type_llvm, data_ptr, loaded_iter);
                }
                if (component_level) {
                    auto* level_type = get_llvm_type(component_level->m_struct_signature, component_level);
                    finalize_struct_components(builder_->CreateBitCast(
                        struct_element, level_type->getPointerTo()), component_level);
                } else if (is_finalizable_type(&struct_t->base, struct_sym, false)) {
                    finalize_struct(struct_element, &struct_t->base, struct_sym, /*array_element=*/true);
                }
            };
            
            llvm_utils_->create_loop("Finalize_array_of_structs", cond_fn , body_fn);

            // Free consecutive structs inserted into array's single class structure `{VTable*, underlying_struct*}
            if(is_class_type){
                auto const class_type_llvm = llvm_utils_->getClassType(struct_sym);
                auto const consecutive_field_ptr = llvm_utils_->CreateGEP2(class_type_llvm, data_ptr, 1);
                auto const consecutive_field_type = class_type_llvm->getStructElementType(1);
                auto const allocated_cosecutive_structs = builder_->CreateLoad(consecutive_field_type, consecutive_field_ptr);
                llvm_utils_->lfortran_free_nocheck(allocated_cosecutive_structs);
                // deallocate class wrapper 
                llvm_utils_->lfortran_free_nocheck(data_ptr);
            }
        }
            
        /**
         * @details It's responsbile of deallocating each element within the array;
         * It's main job is to properly free aggregate types (e.g. struct, class, array of strings, etc.).
         *
         * You should expect a loop and a call to type finalizer.
         * Example : finalize each {i32, i64*} within the array.
         * Notice: it's a utility for `finalize_array`, not meant to be used by other finalizers.
         *
         * @param data_ptr  should be a pointer to array's data (e.g. `i32*` OR `{i64, f32}*`)
         * @param data_type should be the underlying ASR type of the array.
         * @param array_size is lambda object returning array's size. Lazy evaluate as only array of structs requires looping on each element (for now).
         */
        template<typename LazyEval>
        void free_array_data(llvm::Value* data_ptr, ASR::ttype_t* const data_type, ASR::Struct_t* struct_sym, LazyEval &array_size){
            LCOMPILERS_ASSERT(!ASRUtils::is_allocatable_or_pointer(data_type))
            llvm::Type* expected_data_ptr_type = get_llvm_type(data_type, struct_sym)->getPointerTo();
            verify(data_ptr, expected_data_ptr_type);
            switch(data_type->type){
                case ASR::StructType :{ // Loop and free
                    const std::string cache_key = "array_data_"+get_type_key(data_type, struct_sym);
                    llvm::Value* arr_size  = array_size();
                    if(is_cached(cache_key)){
                        builder_->CreateCall(cached_finalizer(cache_key), {data_ptr, arr_size});
                        return;
                    }
                    auto const checkPoint_BB =
                    START_CACHE("array_data_"+get_type_key(data_type, struct_sym), data_ptr, arr_size);
                    free_array_structs(data_ptr, ASR::down_cast<ASR::StructType_t>(data_type), struct_sym, arr_size);
                    END_CACHE(checkPoint_BB);
                }
                break;
                case ASR::String : // Force string finalization on this single string. -- Don't loop, One string holds all.
                    finalize(data_ptr, data_type, struct_sym, false); 
                break; 
                case ASR::Integer :
                case ASR::Real :
                case ASR::Complex :
                case ASR::UnsignedInteger:
                case ASR::Logical :
                case ASR::CPtr:
                // Do Nothing.
                break;
                default:
                throw LCompilersException("Unhandled array type");
            }
        }

        void free_array_ptr_to_consecutive_data(llvm::Value* const ptr, ASR::ttype_t* const t){
            llvm::Value* const ptr_not_null = builder_->CreateICmpNE(
                builder_->CreatePtrToInt(ptr, llvm::Type::getInt64Ty(builder_->getContext())),
                llvm::ConstantInt::get(llvm::Type::getInt64Ty(builder_->getContext()), 0));
            llvm_utils_->create_if_else(ptr_not_null, [this, ptr, t]() {
                if(ASRUtils::extract_type(t)->type == ASR::String){
                    // Array of strings are special handled.
                    // it's always stack allocated. (e.g. StringDescriptor -> {i8*, i64})
                    return;
                } else if (ASRUtils::non_unlimited_polymorphic_class(t)){
                    // Class => {VTable* , underlying_struct*}
                    // Array of non polymorphic classes is speical handled.
                    // Array doesn't allocate consecutive classes, It allocates only one (on stack)
                    // and inserts consecutive structs (heap).
                    // `free_array_data` handles that clean up.
                    return;
                } else if (ASRUtils::is_class_type(t) && ASRUtils::is_unlimited_polymorphic_type(t)) {
                    // ONE-wrapper layout for class(*) arrays: descriptor data points
                    // to wrapper {vptr, i8* payload}. Free payload before wrapper.
                    llvm::Type* const generic_wrapper = llvm::StructType::get(
                        builder_->getContext(), {llvm_utils_->i8_ptr, llvm_utils_->i8_ptr}, true);
                    llvm::Value* const wrapper_ptr = builder_->CreateBitCast(
                        ptr, generic_wrapper->getPointerTo());
                    llvm::Value* const payload_ptr_ref = llvm_utils_->create_gep2(
                        generic_wrapper, wrapper_ptr, 1);
                    llvm::Value* const payload_ptr = builder_->CreateLoad(
                        llvm_utils_->i8_ptr, payload_ptr_ref);
                    llvm::Value* const payload_not_null = builder_->CreateICmpNE(
                        payload_ptr, llvm::ConstantPointerNull::get(llvm_utils_->i8_ptr));
                    llvm_utils_->create_if_else(payload_not_null, [this, payload_ptr, payload_ptr_ref]() {
                        llvm_utils_->lfortran_free_nocheck(payload_ptr);
                        builder_->CreateStore(
                            llvm::ConstantPointerNull::get(llvm_utils_->i8_ptr), payload_ptr_ref);
                    }, [](){});
                }

                llvm_utils_->lfortran_free_nocheck(ptr);
            }, [](){});
        }

/*>>>>>>>>>>>>>>>>>>>>> Utilities <<<<<<<<<<<<<<<<<<<<<<< */

        // Returns LLVM `i1` constant
        llvm::Value* get_bool_constant(bool const b) {
            return llvm::ConstantInt::get(llvm::Type::getInt1Ty(builder_->getContext()), b);
        }


        // Get a unique string key for finalizable ASR types
        std::string get_type_key(ASR::ttype_t* const t, ASR::Struct_t* const struct_sym) {
            std::string key {};
            if(ASRUtils::is_allocatable(t)) {key += "allocatable__";}
            if(ASRUtils::is_pointer(t)) {key += "pointer__";}
            ASR::ttype_t* const t_past = ASRUtils::type_get_past_allocatable_pointer(t);
            if(ASRUtils::is_array_t(t_past)){
                key += "Array_";
                int n_dims = ASRUtils::extract_n_dims_from_ttype(t_past);
                key += std::to_string(n_dims) + "_";
                key += get_type_key(ASRUtils::extract_type(t_past), struct_sym);
            } else if(struct_sym != nullptr) { // StructType or structType Class
                key += ASRUtils::get_type_code(t_past, false, false, false) +"__" +
                       struct_sym->m_name + "_" + struct_sym->m_symtab->get_counter();
                if(auto module = ASRUtils::get_sym_module(&struct_sym->base)) {
                    key += "_of_";
                    key += ASRUtils::mangle_module_name(module->m_name);
                }
            } else {
                key += ASRUtils::get_type_code(t_past, false, false, false);
            }
            return key; 
        }

        /// The vtable slot of the finalizer function of the current mode.
        int vtable_finalizer_slot() const {
            return invoke_user_finalizers_ ? vtable_finalize_slot : vtable_free_slot;
        }

        bool is_cached(const std::string& cache_key) {
            return type_finalizer_cache_.find({invoke_user_finalizers_, cache_key})
                != type_finalizer_cache_.end();
        }

        llvm::Function* cached_finalizer(const std::string& cache_key) {
            return type_finalizer_cache_.at({invoke_user_finalizers_, cache_key});
        }

        /**
         * Starts CACHE mode for the following set of instructions until `END_CACHE` is called.
         * In CACHE mode, we create a finalizer function for the type we're finalizing,
         * 
         * How to use ?
         * - Pass a unqiue cache for the following set of instructions (mainly tagged by the type we're finalizing)
         * - Pass the signature of the finalizer function. Those are caught by reference, We direct them to the parameters of the finalizer function.
         * - Use returned BasicBlock as the revert point to jump back to after finishing the finalizer function.
         */
        template <typename... SignatureArgs>
        llvm::BasicBlock* START_CACHE(const std::string &cache_key, SignatureArgs&&... signature_args) {
            static_assert((std::is_same_v<llvm::Value*, std::decay_t<SignatureArgs>> && ...));

            LCOMPILERS_ASSERT_MSG(!is_cached(cache_key),
                                "Cache already exists, Please use it.")

            std::vector<llvm::Value**> args {&signature_args...};

            // Fetch function signature
            std::vector<llvm::Type*> arg_types;
            for (llvm::Value** arg: args) {
                LCOMPILERS_ASSERT(*arg)
                arg_types.push_back((*arg)->getType());
            }

            auto *const finalizer_fn_type = llvm::FunctionType::get(
                llvm::Type::getVoidTy(builder_->getContext()),
                arg_types, false);
            auto *const finalizer_fn = llvm::Function::Create(finalizer_fn_type,
                llvm::Function::InternalLinkage,
                (invoke_user_finalizers_ ? "finalize_" : "release_") + cache_key,
                llvm_utils_->module);

            type_finalizer_cache_[{invoke_user_finalizers_, cache_key}] = finalizer_fn;
            builder_->CreateCall(finalizer_fn, {signature_args...}); // Insert call to the finalizer in the current block
            
            llvm::BasicBlock *const saved_BB = builder_->GetInsertBlock();
            LCOMPILERS_ASSERT(saved_BB)
            // We don't jump between insert points, No need to save insertpoint.

            llvm::BasicBlock *const entry = llvm::BasicBlock::Create(
                builder_->getContext(), "entry", finalizer_fn);
            builder_->SetInsertPoint(entry);
            
            {// Direct passed arg to function's args
            int i = 0;
            for(auto &fn_arg : finalizer_fn->args()) {
                *(args[i++]) = &fn_arg;
            }
            LCOMPILERS_ASSERT(i == (int)args.size())
            }

            return saved_BB;
        }

        /**
         * Finishes `START_CACHE` job by reverting back to the passed BasicBlock.
         * It also terminates the function body with `return void`
         */
        void END_CACHE(llvm::BasicBlock* revert_bb) {
            LCOMPILERS_ASSERT(revert_bb)
            LCOMPILERS_ASSERT_MSG(!LLVM::get_terminator(builder_->GetInsertBlock()),
                "`END CACHE` adds the terminator, not expected to be added by other utility")
            builder_->CreateRetVoid();
            builder_->SetInsertPoint(revert_bb);
        }

        llvm::Value* call_cached_finalizer(const std::string& cache_key,
                const std::vector<llvm::Value*>& call_args) {
            llvm::Function* fn = cached_finalizer(cache_key);
            std::vector<llvm::Value*> fixed_args = call_args;
            llvm::FunctionType* fnty = fn->getFunctionType();
            for (size_t i = 0; i < fixed_args.size() && i < fnty->getNumParams(); i++) {
                if (fixed_args[i]->getType() != fnty->getParamType(checked_integer_cast<unsigned>(i))) {
                    fixed_args[i] = builder_->CreateBitCast(fixed_args[i], fnty->getParamType(checked_integer_cast<unsigned>(i)));
                }
            }
            return builder_->CreateCall(fn, fixed_args);
        }

        /**
          * Takes a finalization process and wrap it in allocated or not check to avoid nullptr dereference.
          * @param ptr pointer to SSA value that needs to be checked
          * @param t ASR type reflecting the SSA value type
          * @param struct_sym current struct if `t` is a StructType or related to a structtype (e.g. array of structs)
          * @param fin the finalization process that will be executed if (allocated == TRUE)
          */ 
         
         template <typename finProcess>
         void check_if_allocated_then_finalize(llvm::Value* const ptr, ASR::ttype_t* const t, ASR::Struct_t* const struct_sym, finProcess fin){
             auto const null_ptr_const = llvm::ConstantPointerNull::get(
                 get_llvm_type(ASRUtils::type_get_past_allocatable_pointer(t), struct_sym)->getPointerTo());
            llvm_utils_->create_if_else(builder_->CreateICmpNE(ptr, null_ptr_const), fin, [](){}, "is_allocated");
        }
        /**
         * Takes a finalization process and wrap it in allocated or not check to avoid nullptr dereference.
         * @param ptr pointer to SSA value that needs to be checked
         * @param t llvm type of ptr.
         * @param fin the finalization process that will be executed if (allocated == TRUE)
         */ 
        template <typename finProcess>
        void check_if_allocated_then_finalize(llvm::Value* const ptr, llvm::Type* const t, finProcess fin){
            LCOMPILERS_ASSERT_MSG(t->isPointerTy(), "Expected a pointer type")
            auto const null_ptr_const = llvm::ConstantPointerNull::get(llvm::dyn_cast<llvm::PointerType>(t));
            llvm_utils_->create_if_else(builder_->CreateICmpNE(ptr, null_ptr_const), fin, [](){}, "is_allocated");
        }

        /**
         * Calls `fin` if the allocatable array with the descriptor `ptr` is
         * allocated. The descriptor of an allocatable array exists whether it
         * is allocated or not, so its data pointer is checked as well.
         * @param arr_type ASR array type of `ptr` (past allocatable).
         */
        template <typename finProcess>
        void check_if_array_allocated_then_finalize(llvm::Value* const ptr, ASR::ttype_t* const arr_type,
                ASR::Struct_t* const struct_sym, finProcess fin){
            LCOMPILERS_ASSERT(ASRUtils::extract_physical_type(arr_type)
                == ASR::array_physical_typeType::DescriptorArray)
            check_if_allocated_then_finalize(ptr, arr_type, struct_sym, [&]() {
                llvm::Type* const arr_llvm_type = get_llvm_type(arr_type, struct_sym);
                llvm::Type* const data_type = get_llvm_type(
                    ASRUtils::type_get_past_array(arr_type), struct_sym)->getPointerTo();
                llvm::Value* const data = llvm_utils_->CreateLoad2(data_type,
                    llvm_utils_->create_gep2(arr_llvm_type, ptr, 0));
                check_if_allocated_then_finalize(data, data_type, fin);
            });
        }

        /// Gets Struct (if any) from Variable
        /// Returns nullptr if variable isn't binded to a struct symbol.
        ASR::Struct_t* get_struct_sym(ASR::Variable_t* var){
            if(var->m_type_declaration){
                auto const v_declaration_sym_past = ASRUtils::symbol_get_past_external(var->m_type_declaration);
                if(ASR::is_a<ASR::Struct_t>(*v_declaration_sym_past)) 
                    return ASR::down_cast<ASR::Struct_t>(v_declaration_sym_past);
            }
            return nullptr;
        }

        /// Is this symbolTable owned by a Struct
        bool is_struct_symtab(SymbolTable* const symtab){
            ASR::asr_t* const asr_owner = symtab->asr_owner;
            return ASR::is_a<ASR::symbol_t>(*asr_owner)
                && ASR::is_a<ASR::Struct_t>(*ASR::down_cast<ASR::symbol_t>(asr_owner));
        }

        /**
         * @brief Return LLVM type of the passed ASR type.
         *
         * @param type the ASR type we want its LLVM corresponding type.
         * @param struct_sym current struct if `type` contains StructType type (e.g. array of struct), nullptr if no StructType present. 
         */
        llvm::Type* get_llvm_type(ASR::ttype_t* type, ASR::Struct_t* struct_sym){
            // TODO : Uncomment line below
            // LCOMPILERS_ASSERT(!(ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(type)) ^ (struct_sym != nullptr)))
            // Note: must not be `static` — across separate-compilation units
            // the Allocator backing this expression is destroyed between
            // compilations, leaving a dangling pointer for subsequent calls.
            auto const dummy_var_symbol = ASRUtils::EXPR(ASR::make_Var_t(al_, type->base.loc, nullptr));
            ASR::down_cast<ASR::Var_t>(dummy_var_symbol)->m_v = (ASR::symbol_t*)struct_sym;
            return llvm_utils_->get_type_from_ttype_t_util(dummy_var_symbol, type, llvm_utils_->module);
        }

        /// Check if the nature of the variable can't be finalized
        static bool not_finalizable_variable(ASR::Variable_t* const v){
            if (v->m_storage == ASR::storage_typeType::Association) return true;
            // The storage of a common block outlives every scope that
            // declares the block, and a HostAssociated variable denotes a
            // variable of the host, which the host owns.
            if (!ASRUtils::has_own_storage(*v)) {
                return true;
            }
            if (LLVM::is_struct_value_dummy_copied(*v)) {
                return false;
            }
            /* TODO :: Handle non local + `Value` attribute. */
            if (v->m_intent != ASR::Local) {
                // Most non-local variables are not owned by this scope and must
                // not be finalized here. One exception appears with ENTRY lowering:
                // extra return variables are emitted as intent(return_var) locals.
                // We should finalize those, but still skip the actual function
                // return variable, which is owned by the caller.
                if (v->m_intent == ASR::intentType::ReturnVar) {
                    ASR::symbol_t* owner = ASR::down_cast<ASR::symbol_t>(
                        v->m_parent_symtab->asr_owner);
                    if (!ASR::is_a<ASR::Function_t>(*owner)) {
                        return true;
                    }
                    ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(owner);
                    if (fn->m_return_var && ASR::is_a<ASR::Var_t>(*fn->m_return_var)) {
                        ASR::symbol_t* ret_sym = ASR::down_cast<ASR::Var_t>(
                            fn->m_return_var)->m_v;
                        if (ret_sym == &v->base) {
                            return true;
                        }
                    }
                } else {
                    return true;
                }
            }
            if (v->m_storage == ASR::Parameter) {
                // Keep most PARAMETER symbols non-finalizable. A narrow
                // exception is a parameter struct whose runtime construction
                // can allocate member storage (for example, character members
                // initialized from constructors). Those need scope-exit
                // finalization to avoid leaks.
                ASR::symbol_t* owner = ASR::down_cast<ASR::symbol_t>(
                    v->m_parent_symtab->asr_owner);
                ASR::ttype_t* t = ASRUtils::type_get_past_array(v->m_type);
                if (ASR::is_a<ASR::StructType_t>(*t)) {
                    if (ASR::is_a<ASR::Program_t>(*owner)) {
                        return false;
                    }
                    // The nested_vars pass gives a procedure its own copy of
                    // a parameter it reaches through host association, and
                    // declare_vars sets up the copy's character members on
                    // every call, so the procedure owns that storage. A
                    // module's parameters are globals, which the program
                    // finalizes at exit.
                    if (!ASR::is_a<ASR::Module_t>(*owner)
                            && v->m_type_declaration != nullptr
                            && ASRUtils::struct_has_character_member(
                                ASR::down_cast<ASR::Struct_t>(
                                    ASRUtils::symbol_get_past_external(
                                        v->m_type_declaration)))) {
                        return false;
                    }
                }
                return true;
            }
            if (v->m_storage == ASR::Save) {
                // Save variables in functions persist across calls and must not
                // be finalized at function exit.  In the main Program and in
                // Modules, finalize_symtab only runs at program exit (and for
                // Modules, only when --detect-leaks is enabled).
                ASR::symbol_t* owner = ASR::down_cast<ASR::symbol_t>(
                    v->m_parent_symtab->asr_owner);
                if (ASR::is_a<ASR::Module_t>(*owner)) {
                    // A module variable lives until the program ends whether or
                    // not it has SAVE, so it is released at program exit like
                    // the module's other variables, below, except the class
                    // wrapper of a scalar class pointer with SAVE: that wrapper
                    // is static storage (get_static_class_wrapper in
                    // asr_to_llvm.cpp).
                    bool static_class_wrapper = ASRUtils::is_pointer(v->m_type)
                        && !ASRUtils::is_array(v->m_type)
                        && ASRUtils::is_class_type(ASRUtils::extract_type(v->m_type));
                    if (static_class_wrapper) {
                        return true;
                    }
                } else if (ASR::is_a<ASR::Program_t>(*owner)) {
                    if (ASRUtils::is_allocatable(v->m_type)) {
                        return false;
                    }
                    ASR::ttype_t* t = ASRUtils::type_get_past_array(v->m_type);
                    if (ASR::is_a<ASR::StructType_t>(*t)) {
                        return false;
                    }
                    return true;
                } else {
                    return true;
                }
            }
            // Module-scope non-allocatable, non-pointer string variables
            // (including arrays of strings) have their data in static global
            // buffers.  Attempting to free them crashes the leak detector.
            // The same applies to module-scope struct variables that are
            // statically initialized at compile time (e.g. COMMON block
            // struct instances populated via BLOCK DATA): their character
            // members point at constant string globals, not heap memory.
            {
                ASR::symbol_t* owner = ASR::down_cast<ASR::symbol_t>(
                    v->m_parent_symtab->asr_owner);
                if (ASR::is_a<ASR::Module_t>(*owner)
                        && !ASRUtils::is_allocatable(v->m_type)
                        && !ASRUtils::is_pointer(v->m_type)) {
                    ASR::ttype_t* base_t = ASRUtils::type_get_past_array(v->m_type);
                    if (ASR::is_a<ASR::String_t>(*base_t)) {
                        return true;
                    }
                    if (ASR::is_a<ASR::StructType_t>(*base_t)
                            && v->m_symbolic_value != nullptr) {
                        if (ASR::is_a<ASR::ArrayBroadcast_t>(*v->m_symbolic_value)) {
                            return false;
                        }
                        return true;
                    }
                }
            }
            return false;
        }

        static bool non_deallocatable_construct(ASR::asr_t* const s){ // Can't deallocate
            ASR::symbol_t* sym = ASR::is_a<ASR::symbol_t>(*s) ? ASR::down_cast<ASR::symbol_t>(s) : nullptr;
            const bool is_interface = sym && ASR::is_a<ASR::Function_t>(*sym)
                                      && ASRUtils::is_declaration_deftype(
                                          ASRUtils::get_FunctionType(sym)->m_deftype);
            const bool is_external_abi = sym && ASR::is_a<ASR::Function_t>(*sym)
                                      && ASRUtils::get_FunctionType(sym)->m_abi == ASR::ExternalUndefined;
            const bool is_TU = !sym && ASR::is_a<ASR::unit_t>(*s) && ASR::is_a<ASR::TranslationUnit_t>(*(ASR::unit_t*)s);
            return is_TU || is_interface || is_external_abi ;
        }

        static bool is_variable(ASR::symbol_t* const s){
            return s->type == ASR::Variable;
        }

        /// Gets LLVM value (LLVM SSA) of the variable.
        /// Type of return is : A pointer to the underlying type.
        llvm::Value* get_llvm_var(ASR::Variable_t* const v){
            LCOMPILERS_ASSERT(!non_deallocatable_construct(v->m_parent_symtab->asr_owner) 
                              && !is_struct_symtab(v->m_parent_symtab))
            llvm::Value* llvm_var {}; {
                const uint64_t v_h = get_hash((ASR::asr_t*)v);
                LCOMPILERS_ASSERT(llvm_utils_->llvm_symtab.find(v_h) != llvm_utils_->llvm_symtab.end());
                llvm_var = llvm_utils_->llvm_symtab[v_h];
            }
            auto const load_needed = LLVM::is_llvm_pointer(*v->m_type);
            if(load_needed){
                auto const variable_llvm_type = get_llvm_type(v->m_type, get_struct_sym(v));
                llvm_var = llvm_utils_->CreateLoad2(variable_llvm_type, llvm_var);
            }
            return llvm_var;
        }

        /**
         * @brief Gets an LLVM pointer to a struct-instance-variable member.
         *
         * @param ptr pointer to the struct.
         * @param struct_ The struct symbol we're working with.
         * @param idx Index (zero based) of the member within the struct we want to get a ptr to.
         */
        llvm::Value* get_ptr_to_struct_variable_member(llvm::Value* const ptr, ASR::Struct_t* const struct_, const int idx) {
            // finalize_struct() unwraps any class wrapper before visiting members.
            verify(ptr, llvm_utils_->getStructType(struct_, llvm_utils_->module, true));
            LCOMPILERS_ASSERT_MSG(!ASRUtils::is_unlimited_polymorphic_type(&struct_->base),
                              "This utility shouldn't be called on unlimited polymorphic struct type")

            bool is_extended = struct_->m_parent != nullptr;
            llvm::Value* const fetched_member = llvm_utils_->create_gep2(
                llvm_utils_->getStructType(struct_, llvm_utils_->module), ptr, idx + is_extended);
            auto const fetched_member_variable = ASR::down_cast<ASR::Variable_t>(struct_->m_symtab->get_symbol(struct_->m_members[idx]));
            auto const fetched_member_asr_type = fetched_member_variable->m_type;
            if(LLVM::is_llvm_pointer(*fetched_member_asr_type)) {
                auto const loaded_fetched_member = llvm_utils_->CreateLoad2(
                    get_llvm_type(fetched_member_asr_type, get_struct_sym(fetched_member_variable)), fetched_member);
                return loaded_fetched_member;
            }
            return fetched_member;
        }
        /**
         * Check if this type is finalizable.
         * It dispatches to other helper functions.
         * @param t ASR type that we're checking
         * @param struct_sym struct symbol of the ASR type (if it's of ASR structType_t)
         * @param in_struct is this type inside a struct symbol. We make decisions based on this info.
         */
        bool is_finalizable_type(ASR::ttype_t* const t, ASR::Struct_t* const struct_sym, const bool in_struct){
            if(ASRUtils::is_allocatable(t)){
                return is_finalizable_type_allocatable(ASR::down_cast<ASR::Allocatable_t>(t), struct_sym, in_struct);
            } else if (ASRUtils::is_pointer(t)){
                return is_finalizable_type_pointer(ASR::down_cast<ASR::Pointer_t>(t), struct_sym, in_struct);
            }
            return is_finalizable_type_atomic(t, struct_sym, in_struct);
        }
        
        /// Does this type (non allocatable, non pointer) require a finalization process
        bool is_finalizable_type_atomic(ASR::ttype_t* const t, ASR::Struct_t* const struct_sym, [[maybe_unused]]const bool in_struct){
            LCOMPILERS_ASSERT_MSG(!ASRUtils::is_allocatable_or_pointer(t), "Doesn't handle allocatable nor pointer")

            switch(t->type){
                case ASR::Integer:
                case ASR::Real:
                case ASR::Complex:
                case ASR::UnsignedInteger:
                case ASR::Logical:
                // An enumeration value is the integer it is stored as.
                case ASR::EnumType:
                    return false;
                case ASR::StructType:{
                    ASR::StructType_t* struc_t = ASR::down_cast<ASR::StructType_t>(t);
                    bool finalizable_struct = false;
                    finalizable_struct |= ASRUtils::is_class_type(t);
                    finalizable_struct |= struc_t->m_is_unlimited_polymorphic;
                    // Check for user-defined FINAL procedures (Fortran 2018 §7.5.6.3)
                    if(struct_sym && struct_sym->n_member_functions > 0) { return true; }
                    if(struct_sym->m_parent){ // Check parent
                        ASR::Struct_t* const parent_struct = ASR::down_cast<ASR::Struct_t>(ASRUtils::symbol_get_past_external(struct_sym->m_parent));
                        finalizable_struct |= is_finalizable_type(parent_struct->m_struct_signature, parent_struct, false);
                    }
                    for(size_t i = 0; (i < struct_sym->n_members) && !finalizable_struct; i++) {
                        auto* member_var = ASR::down_cast<ASR::Variable_t>(
                            struct_sym->m_symtab->get_symbol(struct_sym->m_members[i]));
                        finalizable_struct |= is_finalizable_type(member_var->m_type, get_struct_sym(member_var), true);
                    }
                    return finalizable_struct;
                }
                case ASR::Array:
                    return is_array_finalizable(ASR::down_cast<ASR::Array_t>(t), struct_sym);
                break;
                case ASR::List:
                    return true;
                case ASR::Dict:
                    return true;
                case ASR::Tuple: {
                    ASR::Tuple_t* tuple_t = ASR::down_cast<ASR::Tuple_t>(t);
                    for (size_t i = 0; i < tuple_t->n_type; i++) {
                        if (is_finalizable_type(tuple_t->m_type[i], nullptr, false)) {
                            return true;
                        }
                    }
                    return false;
                }
                case ASR::UnionType:
                return false; // >>>>> TO DO <<<<<
                case ASR::Set:
                return true;
                case ASR::String:
                return true;
                case ASR::FunctionType:
                case ASR::CPtr:
                // A reference refers to a variable that something else owns.
                case ASR::Reference:
                    return false;
                default:
                    throw LCompilersException("Handle this case");
            }
        }

        // Check if a pointer type is finalizable (TRUE for cases where the compiler allocated some descriptor; User must free data himself)
        bool is_finalizable_type_pointer(ASR::Pointer_t* const t, [[maybe_unused]] ASR::Struct_t* const struct_sym, const bool in_struct){
            ASR::ttype_t* const t_past = ASRUtils::type_get_past_allocatable_pointer(&t->base);
            switch(t_past->type){
                case ASR::Array:{
                    const bool in_struct_char_descr_arr = in_struct
                        && ASRUtils::is_character(*t_past)
                        && ASRUtils::is_array_physically_descriptor(t_past);
                    const bool class_descr_array = ASRUtils::is_class_type(ASRUtils::extract_type(t_past))
                        && ASRUtils::is_array_physically_descriptor(t_past);
                    return in_struct_char_descr_arr || class_descr_array;
                }
                case ASR::StructType:
                    return ASRUtils::is_class_type(t_past);
                case ASR::Integer:
                case ASR::Real:
                case ASR::Complex:
                case ASR::UnsignedInteger:
                case ASR::Logical:
                case ASR::List:
                case ASR::Dict:
                case ASR::Tuple:
                case ASR::UnionType:
                case ASR::Set:
                case ASR::String:
                case ASR::FunctionType:
                case ASR::CPtr:
                    return false;
                default:
                    throw LCompilersException("Unhandled ASR pointer type");
            }
        }

        // Check if an allocatable type is finalizable
        bool is_finalizable_type_allocatable(ASR::Allocatable_t* const t, ASR::Struct_t* const struct_sym, const bool  in_struct){
            ASR::ttype_t* const t_past = ASRUtils::type_get_past_allocatable_pointer(&t->base);
            switch(t_past->type){
                case ASR::Integer:
                case ASR::Real:
                case ASR::Complex:
                case ASR::UnsignedInteger:
                case ASR::Logical:
                case ASR::StructType:
                case ASR::String:
                    return true;
                case ASR::Array:
                    return is_finalizable_type_atomic(t_past, struct_sym, in_struct);
                case ASR::FunctionType:
                case ASR::CPtr:
                case ASR::List:
                case ASR::Dict:
                case ASR::Tuple:
                case ASR::UnionType:
                case ASR::Set:
                    return false;
                default:
                    throw LCompilersException("Unhandled ASR allocatable type");
            }
        }
        
        /// Does this array require finalization
        bool is_array_finalizable(ASR::Array_t* const t, ASR::Struct_t* const struct_sym){
            switch (t->m_physical_type) {
                case ASR::DescriptorArray:
                case ASR::PointerArray:
                    return true;
                case ASR::FixedSizeArray:
                case ASR::SIMDArray:
                    return is_finalizable_type(t->m_type, struct_sym, false);
                default:
                    return false;
            }
        }

        /**
            * Checks that `ptr` is as same as `llvm_type` 
            * @param ptr must be a ptr to the underlying type
            * @param llvm_type the llvm type we want ptr to be as same as.
            *
            * @details Only functional with debug mode.
         */
        void verify(llvm::Value* const ptr, llvm::Type* const llvm_type){
        #if !defined(WITH_LFORTRAN_ASSERT)
            return (void)(ptr && llvm_type);
        #else
            auto const ptr_type = ptr->getType();
            if( !ptr_type->isPointerTy() ) throw LCompilersException("`ptr` is expected to be pointer");
            if( ptr_type != llvm_type ){
                throw LCompilersException(
                    "Unmatching Types :\n"
                        "ptr_type -->" + llvm_utils_->get_llvm_type_as_string(ptr_type) + "\n"
                    + "ptr to actual type -->" + llvm_utils_->get_llvm_type_as_string(llvm_type) + "\n");
            }
        #endif
        }

        /// Inserts a Basic block only for the sake of IR readability.
        void insert_BB_for_readability(const char* bb_name){
            auto const BB = llvm::BasicBlock::Create(builder_->getContext(), bb_name);
            llvm_utils_->start_new_block(BB);
        }

        /// Inserts null into freed ptr holder -- Useful only for debugging and deallocation statement
        void insert_null(llvm::Type* null_type, llvm::Value* ptr){ 
            #if LLVM_VERSION_MAJOR <= 15
                if(!(ptr->getType()->isPointerTy() && ptr->getType()->getPointerElementType()->isPointerTy()))
                    throw LCompilersException("ptr parameter must be a PTR to PTR type.");
            #endif
            builder_->CreateStore(
                llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(null_type)), ptr);
        }

        void check_all_caches_done_properly(){
            for(auto const& cache_pair : type_finalizer_cache_){
                if(LLVM::get_terminator(&cache_pair.second->back()) == nullptr){
                    throw LCompilersException("Cache function" + 
                            cache_pair.second->getName().str() +
                            "Not properly created");
                }
                
            }
        }

    public:

/*>>>>>>>>>>>>>>>>>>>>> Entry <<<<<<<<<<<<<<<<<<<<<<< */

        /// Generates code with `fin` that calls final subroutines or not.
        template <typename Fn>
        void with_final_subroutines(const bool call_final_subroutines, Fn fin) {
            RestoreMode restore{invoke_user_finalizers_, invoke_user_finalizers_};
            invoke_user_finalizers_ = call_final_subroutines;
            fin();
        }

        /**
         * Call the final subroutine of `struct_sym` whose dummy argument is a
         * scalar (`select_final_procedure` for rank 0), if the type has one,
         * on the scalar struct at `ptr`. This is step 1 of finalizing a scalar
         * entity of that type (F2018 7.5.6.2).
         * Only the type's own final subroutines are considered: those of its
         * parent type apply to the parent component.
         */
        void call_scalar_final_procedure(llvm::Value* const ptr, ASR::Struct_t* const struct_sym) {
            if (!invoke_user_finalizers_) return;
            ASR::Function_t* const final_proc = select_final_procedure(struct_sym, 0);
            if (final_proc == nullptr) return;
            uint64_t fh = get_hash((ASR::asr_t*)final_proc);
            if (llvm_symtab_fn_.find(fh) != llvm_symtab_fn_.end()) {
                llvm::Function* const fn = llvm_symtab_fn_[fh];
                builder_->CreateCall(fn, {builder_->CreateBitCast(ptr,
                    fn->getFunctionType()->getParamType(0))});
            }
        }

        /**
         * Finalize a temporary expression value (e.g. a TupleConstant temp
         * after it has been deep-copied into a list). Frees any heap
         * resources owned by the value.
         */
        void finalize_temporary(llvm::Value* const ptr, ASR::ttype_t* const t) {
            if (!is_finalizable_type(t, nullptr, false)) return;
            finalize_type(ptr, t, nullptr);
        }

        /**
         * Free the storage owned by `n_elements` consecutive array elements
         * starting at `data` (e.g. the string buffers and allocatable
         * components of structs), without freeing the elements themselves.
         */
        void finalize_array_elements(llvm::Value* const data, llvm::Value* const n_elements,
                ASR::ttype_t* const elem_type, ASR::Struct_t* const struct_sym) {
            if (!is_finalizable_type(elem_type, struct_sym, false)) return;
            auto const array_size = [&]() { return n_elements; };
            free_array_data(data, elem_type, struct_sym, array_size);
        }

        /**
         * F2018 7.5.6.2 steps 1-3 for a nonpolymorphic derived-type array
         * `ptr` being explicitly deallocated: see finalize_array_entity().
         */
        void finalize_array_before_deallocate(llvm::Value* const ptr,
                ASR::ttype_t* const arr_type, ASR::Struct_t* const struct_sym) {
            finalize_array_entity(ptr, arr_type, struct_sym,
                ASRUtils::extract_n_dims_from_ttype(arr_type));
        }

        /**
         * F2018 7.5.6.3 p7: a nonpointer, nonallocatable INTENT(OUT) array
         * dummy argument `ptr` is finalized when the procedure is invoked.
         * The intent_out_deallocate pass handles component cleanup.
         * Also used for an array component that is overwritten by an
         * intrinsic assignment of its structure (F2018 7.5.6.3 p1).
         */
        void call_array_final_of_intent_out(llvm::Value* const ptr,
                ASR::ttype_t* const arr_type, ASR::Struct_t* const struct_sym) {
            int rank = ASRUtils::extract_n_dims_from_ttype(arr_type);
            for (auto* level = struct_sym; level; level = get_parent_struct(level)) {
                call_final_procedure(select_final_procedure(level, rank),
                    ptr, arr_type, struct_sym, level);
            }
        }

        /**
         * Whether finalizing an array of `struct_sym` with rank `rank` calls
         * other final subroutines than finalizing its elements as scalars.
         */
        bool array_final_differs_from_scalar(ASR::Struct_t* const struct_sym, int rank) {
            for (auto* level = struct_sym; level; level = get_parent_struct(level)) {
                if (select_final_procedure(level, rank) != select_final_procedure(level, 0)) {
                    return true;
                }
            }
            return false;
        }

        /// Whether `struct_sym` or an ancestor has a final subroutine that
        /// applies to a scalar.
        bool chain_has_scalar_final(ASR::Struct_t* const struct_sym) {
            for (auto* level = struct_sym; level; level = get_parent_struct(level)) {
                if (select_final_procedure(level, 0) != nullptr) return true;
            }
            return false;
        }

        /**
         * Finalize nested allocatable components before explicit deallocate.
         * This ensures nested allocatables are freed before the outer structure.
         */
        void finalize_before_deallocate(llvm::Value* const ptr, ASR::ttype_t* const t,
                ASR::Struct_t* const struct_sym, bool in_struct) {
            ASR::ttype_t* const t_past = ASRUtils::type_get_past_allocatable_pointer(t);
            switch(t_past->type) {
                case ASR::Array: {
                    ASR::Array_t* const arr_t = ASR::down_cast<ASR::Array_t>(t_past);
                    if (arr_t->m_type->type != ASR::StructType) { return; }
                    if (!ASRUtils::is_class_type(arr_t->m_type)) {
                        finalize_array_entity(ptr, t_past, struct_sym, arr_t->n_dims);
                        return;
                    }

                    if (ASRUtils::is_class_type(arr_t->m_type)
                        && ASRUtils::is_unlimited_polymorphic_type(arr_t->m_type)) {
                        // class(*) descriptor arrays use ONE-wrapper storage:
                        // descriptor.data -> wrapper {vptr, i8* payload}.
                        // For explicit deallocate, finalize all elements and free payload;
                        // wrapper is freed by call_lfortran_free() in asr_to_llvm.
                        auto *const arr_llvm_t = get_llvm_type(t_past, struct_sym);
                        auto *const elem_llvm_t = get_llvm_type(arr_t->m_type, struct_sym);
                        llvm::Value* const wrapper_ptr_ref =
                            llvm_utils_->create_gep2(arr_llvm_t, ptr, 0);
                        llvm::Value* const wrapper_ptr = builder_->CreateLoad(
                            elem_llvm_t->getPointerTo(), wrapper_ptr_ref);
                        llvm::Value* const wrapper_not_null = builder_->CreateICmpNE(
                            wrapper_ptr,
                            llvm::ConstantPointerNull::get(
                                llvm::cast<llvm::PointerType>(elem_llvm_t->getPointerTo())));
                        llvm_utils_->create_if_else(wrapper_not_null, [&]() {
                            llvm::Value* arr_size = llvm_utils_->get_array_size(
                                ptr, arr_llvm_t, t_past, &asr_to_llvm_visitor_);
                            finalize_upoly_array_elements(wrapper_ptr,
                                ASR::down_cast<ASR::StructType_t>(arr_t->m_type),
                                struct_sym, arr_size);
                        }, [](){});
                        return;
                    }

                    if (!is_finalizable_type(arr_t->m_type, struct_sym, in_struct)) { return; }
                    // Finalize array elements but don't free the array data itself
                    auto *const arr_llvm_t = get_llvm_type(t_past, struct_sym);
                    auto *const arrayType_llvm_t = get_llvm_type(arr_t->m_type, struct_sym);
                    auto const array_size_lazy = [&]() {
                        return llvm_utils_->get_array_size(ptr, arr_llvm_t, t_past, &asr_to_llvm_visitor_);
                    };
                    auto const data = builder_->CreateLoad(arrayType_llvm_t->getPointerTo(),
                        llvm_utils_->create_gep2(arr_llvm_t, ptr, 0));
                    check_if_allocated_then_finalize(data, arr_t->m_type, struct_sym, [&](){
                        free_array_data(data, arr_t->m_type, struct_sym, array_size_lazy);
                    });
                    return;
                }
                case ASR::StructType: {
                    auto t_past_ptr = ASRUtils::type_get_past_pointer(t); // Pointer variables doesn't get finalized (This function handles deallocation) -- bypass it
                    if (!is_finalizable_type(t_past_ptr, struct_sym, in_struct)) { return; }
                    if (ASRUtils::is_pointer(t) && !ASRUtils::is_class_type(t_past)) {
                        check_userDefinedFinalizer_then_finalize(
                            ptr, t_past, struct_sym, in_struct);
                    } else {
                        finalize(ptr, t_past_ptr, struct_sym, in_struct);
                    }
                    return;
                }
                default:
                    return;
            }
            (void)in_struct;  // May be used in future for dimension descriptor handling
        }

        /**
         * Finalize (when `call_final_subroutines` is true) and free an
         * allocatable derived-type or polymorphic component `ptr` (already
         * loaded from its enclosing struct). Does nothing if `ptr` is null.
         */
        void finalize_allocatable_component(llvm::Value* const ptr,
                ASR::ttype_t* const t, ASR::Struct_t* const struct_sym,
                llvm::Value* const call_final_subroutines) {
            LCOMPILERS_ASSERT(ASRUtils::is_allocatable(t))
            if (!is_finalizable_type(t, struct_sym, true)) { return; }
            if (llvm::ConstantInt* c = llvm::dyn_cast<llvm::ConstantInt>(call_final_subroutines)) {
                with_final_subroutines(c->isOne(), [&]() {
                    check_userDefinedFinalizer_then_finalize(ptr, t, struct_sym, true);
                });
                return;
            }
            llvm_utils_->create_if_else(call_final_subroutines, [&]() {
                with_final_subroutines(true, [&]() {
                    check_userDefinedFinalizer_then_finalize(ptr, t, struct_sym, true);
                });
            }, [&]() {
                with_final_subroutines(false, [&]() {
                    check_userDefinedFinalizer_then_finalize(ptr, t, struct_sym, true);
                });
            });
        }


        /**
         * @param call_final_subroutines False when the program terminates:
         *        the variables are then not finalized (F2018 7.5.6.4), only
         *        their memory is freed.
         */
        void finalize_symtab(SymbolTable* symtab, const bool call_final_subroutines = true,
                const std::set<const ASR::Variable_t*>* skip_vars = nullptr){
            LCOMPILERS_ASSERT(!non_deallocatable_construct(symtab->asr_owner))
            auto const finalize_str = std::string("FINALIZE_SYMTABLE_") + 
                                      std::string(ASRUtils::symbol_name(ASR::down_cast<ASR::symbol_t>(symtab->asr_owner)));
            insert_BB_for_readability(finalize_str.c_str());


            auto MAP = symtab->get_scope();
            with_final_subroutines(call_final_subroutines, [&]() {
                for(auto &str_sym_pair : MAP){
                    ASR::symbol_t* const sym = str_sym_pair.second;
                    if (is_variable(sym)){
                        ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
                        if (skip_vars && skip_vars->count(v) > 0) {
                            continue;
                        }
                        finalize_variable(v);
                    }
                }
            });
            LCOMPILERS_ASSERT([&]() { check_all_caches_done_properly(); return true;}());
        }

        /**
         * Release a save variable's storage at program exit, without FINAL.
         *
         * A procedure's save variable outlives every call, so
         * `not_finalizable_variable` keeps it out of that procedure's own
         * scope finalization. Its struct members may still own heap storage
         * that the procedure allocated on its first call (string buffers,
         * array descriptors), and the program is what owns it, so the caller
         * finalizes it here when the program ends.
         *
         * @param v the save variable
         * @param ptr llvm global holding it
         */
        void finalize_saved_struct_variable(ASR::Variable_t* const v, llvm::Value* const ptr){
            ASR::Struct_t* const struct_sym = get_struct_sym(v);
            if(!is_finalizable_type(v->m_type, struct_sym, false)) { return; }
            insert_BB_for_readability((std::string("Finalize_Saved_Variable_") + v->m_name).c_str());
            // The program is terminating, so the variable is not finalized
            // (F2018 7.5.6.4): only its memory is freed.
            with_final_subroutines(false, [&]() {
                check_userDefinedFinalizer_then_finalize(ptr, v->m_type, struct_sym, false);
            });
        }

        /**
         * Free a SAVE allocatable array of a procedure at program exit.
         *
         * Like `finalize_saved_struct_variable`: the array outlives every
         * call to its procedure, so only the program can free what it holds.
         *
         * @param v the save variable
         * @param ptr llvm global holding the pointer to its descriptor
         */
        void finalize_saved_allocatable_array(ASR::Variable_t* const v, llvm::Value* const ptr){
            LCOMPILERS_ASSERT(ASRUtils::is_allocatable(v->m_type) && ASRUtils::is_array(v->m_type))
            ASR::Struct_t* const struct_sym = get_struct_sym(v);
            if(!is_finalizable_type(v->m_type, struct_sym, false)) { return; }
            insert_BB_for_readability((std::string("Finalize_Saved_Variable_") + v->m_name).c_str());
            llvm::Value* const array_desc = LLVM::is_llvm_pointer(*v->m_type)
                ? llvm_utils_->CreateLoad2(get_llvm_type(v->m_type, struct_sym), ptr)
                : ptr;
            // The program is terminating, so the variable is not finalized
            // (F2018 7.5.6.4): only its memory is freed.
            with_final_subroutines(false, [&]() {
                check_userDefinedFinalizer_then_finalize(array_desc, v->m_type, struct_sym, false);
            });
        }

        /**
         * Free a SAVE allocatable scalar of a procedure or block at program exit.
         *
         * Like `finalize_saved_struct_variable` and
         * `finalize_saved_allocatable_array`: the variable outlives every call
         * to its procedure, so only the program can free what it holds. Its
         * global is zero-initialized (null pointer or null string descriptor),
         * so finalizing it when the procedure was never called is a safe no-op.
         *
         * @param v the save variable
         * @param ptr llvm global holding the variable (or pointer to it)
         */
        void finalize_saved_allocatable_scalar(ASR::Variable_t* const v, llvm::Value* const ptr){
            LCOMPILERS_ASSERT(ASRUtils::is_allocatable(v->m_type) && !ASRUtils::is_array(v->m_type))
            ASR::Struct_t* const struct_sym = get_struct_sym(v);
            if(!is_finalizable_type(v->m_type, struct_sym, false)) { return; }
            insert_BB_for_readability((std::string("Finalize_Saved_Variable_") + v->m_name).c_str());
            llvm::Value* llvm_var = ptr;
            if (LLVM::is_llvm_pointer(*v->m_type)) {
                llvm_var = llvm_utils_->CreateLoad2(
                    get_llvm_type(v->m_type, struct_sym), ptr);
            }
            // The program is terminating, so the variable is not finalized
            // (F2018 7.5.6.4): only its memory is freed.
            with_final_subroutines(false, [&]() {
                check_userDefinedFinalizer_then_finalize(llvm_var, v->m_type, struct_sym, false);
            });
        }

        // Wrapper to the `get_UPoly_finalize_fn(ASR::ttype_t*, ASR::Struct_t*, bool)` below
        llvm::Function* get_UPoly_finalize_fn(ASR::Struct_t* const struct_sym,
                const bool call_final_subroutines = true){
            ASR::StructType_t* const struct_t = ASR::down_cast<ASR::StructType_t>(struct_sym->m_struct_signature);
            return get_UPoly_finalize_fn(&struct_t->base, struct_sym, call_final_subroutines);
        }

        /**
         * @brief Get a finalizer function for a type that's gonna be used with unlimited polymorphic type.
         *
         * Example : `allocate(INTEGER :: Upoly_variable)`
         * We need to return a function that should be able to finalize an integer type that is gonna be wrapped in an unlimited polymorphic wrapper. 
         * @param type The type we're allocating the Upoly against. 
         * @param struct_sym StructSymbol bounded to type type .
         * @param call_final_subroutines Whether the function calls the final
         *        subroutines (for `vtable_finalize_slot`) or only frees the
         *        memory (for `vtable_free_slot`).
         */
        llvm::Function* get_UPoly_finalize_fn(ASR::ttype_t* const type,
                ASR::Struct_t* const struct_sym = nullptr,
                const bool call_final_subroutines = true){
            return get_raw_finalizer(type, struct_sym, call_final_subroutines);
        }

        llvm::Function* get_storage_release_fn(ASR::ttype_t* const type,
                ASR::Struct_t* const struct_sym = nullptr) {
            return get_raw_finalizer(type, struct_sym, false);
        }

        llvm::Function* get_raw_finalizer(ASR::ttype_t* const type,
                ASR::Struct_t* const struct_sym, bool invoke_user_finalizers) {
            RestoreMode restore{invoke_user_finalizers_, invoke_user_finalizers_};
            invoke_user_finalizers_ = invoke_user_finalizers;
            LCOMPILERS_ASSERT(type)
            const std::string cache_key = get_type_key(type, struct_sym)+"_for_UPoly";
            if(is_cached(cache_key)){
                return cached_finalizer(cache_key);
            }
            /* Create function with agnostic argument type `i8*`*/
            /* It will convert i8* to the appropriate type to operate on */

            auto *const fn_type = llvm::FunctionType::get(
                llvm::Type::getVoidTy(builder_->getContext()),
                {llvm::Type::getInt8Ty(builder_->getContext())->getPointerTo()}, false); /* void fn(i8* %ptr) */ 
            auto *const fn = llvm::Function::Create(fn_type,
                llvm::Function::InternalLinkage,
                (invoke_user_finalizers_ ? "finalize_" : "release_") + cache_key,
                llvm_utils_->module);
            type_finalizer_cache_[{invoke_user_finalizers_, cache_key}] = fn;
                
                
            llvm::BasicBlock *const saved_BB = builder_->GetInsertBlock();
            LCOMPILERS_ASSERT(saved_BB)
            llvm::BasicBlock *const entry = llvm::BasicBlock::Create(builder_->getContext(), "entry", fn);
            builder_->SetInsertPoint(entry);

            llvm::Value* const i8_ptr_arg = &fn->args().begin()[0];
            ASR::ttype_t* const type_past = ASRUtils::type_get_past_allocatable_pointer(type);
            llvm::Type*  const llvm_type = get_llvm_type(type_past, struct_sym);
            LCOMPILERS_ASSERT_MSG(!llvm_type->isPointerTy()
                || ASR::is_a<ASR::CPtr_t>(*type_past)
                || ASR::is_a<ASR::FunctionType_t>(*type_past), "Expected a not pointer type")
            llvm::Value* const correctly_typed_ptr = builder_->CreateBitCast(i8_ptr_arg, llvm_type->getPointerTo());
            check_userDefinedFinalizer_then_finalize(correctly_typed_ptr, type, struct_sym, false);


            // Set terminal block + Revert
            builder_->CreateRetVoid();
            builder_->SetInsertPoint(saved_BB);
            return fn;
        }
    };

    class LLVMList {
        private:

            llvm::LLVMContext& context;
            LLVMUtils* llvm_utils;
            llvm::IRBuilder<>* builder;

            std::map<std::string, std::tuple<llvm::Type*, int32_t, llvm::Type*>> typecode2listtype;

            void resize_if_needed_using_typecode(std::string& type_code, llvm::Value* list, llvm::Value* n,
                                                  llvm::Value* capacity, int32_t type_size,
                                                  llvm::Type* el_type, llvm::Module* module);

            void shift_end_point_by_one_using_typecode(std::string& type_code, llvm::Value* list);

        public:

            LLVMList(llvm::LLVMContext& context_, LLVMUtils* llvm_utils,
                     llvm::IRBuilder<>* builder);

            llvm::Type* get_list_type(llvm::Type* el_type, std::string& type_code,
                                        int32_t type_size);

            void list_init(std::string& type_code, llvm::Value* list,
                           llvm::Module* module, llvm::Value* initial_capacity,
                           llvm::Value* n);

            void list_init(std::string& type_code, llvm::Value* list,
                            llvm::Module* module, int32_t initial_capacity=1,
                            int32_t n=0);

            llvm::Value* get_pointer_to_list_data_using_type(llvm::Type* list_type, llvm::Value* list);

            llvm::Value* get_pointer_to_current_end_point_using_type(llvm::Type* list_type, llvm::Value* list);

            llvm::Value* get_pointer_to_current_capacity_using_type(llvm::Type* list_type, llvm::Value* list);

            void list_deepcopy(ASR::expr_t* src_expr, llvm::Value* src, llvm::Value* dest,
                ASR::List_t* list_type, llvm::Module* module);

            void list_deepcopy(ASR::expr_t* src_expr, llvm::Value* src, llvm::Value* dest,
                ASR::ttype_t* element_type, llvm::Module* module);

            llvm::Value* read_item_using_ttype(ASR::ttype_t* el_asr_type, llvm::Value* list, llvm::Value* pos,
                                                   bool enable_bounds_checking,
                                                   llvm::Module* module, bool get_pointer=false);


            llvm::Value* len_using_type(llvm::Type* list_type, llvm::Value* list);

            void check_index_within_bounds_using_type(llvm::Type* list_type, llvm::Value* list, llvm::Value* pos,
                                           llvm::Module* module);

            void write_item(ASR::expr_t* expr, llvm::Value* list, llvm::Value* pos,
                llvm::Value* item, ASR::ttype_t* asr_type,
                bool enable_bounds_checking, llvm::Module* module);

            void write_item_using_ttype(ASR::ttype_t* el_asr_type, llvm::Value* list, llvm::Value* pos,
                            llvm::Value* item, bool enable_bounds_checking,
                            llvm::Module* module);

            void append(ASR::expr_t* list_expr, llvm::Value* list, llvm::Value* item,
                        ASR::ttype_t* asr_type, llvm::Module* module);

            void insert_item(ASR::expr_t* list_expr, llvm::Value* list, llvm::Value* pos,
                            llvm::Value* item, ASR::ttype_t* asr_type,
                            llvm::Module* module);

            void reserve(llvm::Value* list, llvm::Value* n,
                         ASR::ttype_t* asr_type, llvm::Module* module);

            void remove(llvm::Value* list, llvm::Value* item,
                        ASR::ttype_t* item_type, llvm::Module* module);

            llvm::Value* pop_position(ASR::expr_t* list_expr, llvm::Value* list, llvm::Value* pos,
                                      ASR::ttype_t* list_type, llvm::Module* module);

            llvm::Value* pop_last(llvm::Value* list, ASR::ttype_t* list_asr_type, llvm::Module* module);

            void list_clear_using_type(llvm::Type* list_type, llvm::Value* list);

            void reverse(ASR::ttype_t* el_type, llvm::Value* list, llvm::Module* module);

            llvm::Value* find_item_position(llvm::Value* list,
                llvm::Value* item, ASR::ttype_t* item_type,
                llvm::Module* module, llvm::Value* start=nullptr,
                llvm::Value* end=nullptr);

            llvm::Value* index(llvm::Value* list, llvm::Value* item,
                                llvm::Value* start, llvm::Value* end,
                                ASR::ttype_t* item_type, llvm::Module* module);

            llvm::Value* count(llvm::Value* list, llvm::Value* item,
                                ASR::ttype_t* item_type, llvm::Module* module);

            void free_data_using_type(llvm::Type* list_type, llvm::Value* list, llvm::Module* module);

            void free_data_using_type(std::string& type_code, llvm::Value* list, llvm::Module* module);

            llvm::Value* check_list_equality(llvm::Value* l1, llvm::Value* l2, ASR::ttype_t *item_type,
                llvm::LLVMContext& context, llvm::IRBuilder<>* builder, llvm::Module* module);

            llvm::Value* check_list_inequality(llvm::Value* l1, llvm::Value* l2,
                ASR::ttype_t *item_type, llvm::LLVMContext& context,
                llvm::IRBuilder<>* builder, llvm::Module* module,
                int8_t overload_id);

            void list_repeat_copy(ASR::List_t* list_type, llvm::Value* repeat_list, llvm::Value* init_list,
                                  llvm::Value* num_times, llvm::Value* init_list_len,
                                  llvm::Module* module);
    };

    class LLVMStruct {
        private:

            llvm::LLVMContext& context;
            LLVMUtils* llvm_utils;
            llvm::IRBuilder<>* builder;
            std::map<ASR::symbol_t*, llvm::Type*> newclass2vtabtype;
            std::map<uint64_t, llvm::Function*>& llvm_symtab_fn;
            std::function<void(ASR::Struct_t*, llvm::Value*, ASR::ttype_t*, bool)> allocate_struct_array_members;
            LLVMFinalize &finalizer_instnace;

            // F2023 10.2.1.3: if struct_t has type-bound assignment(=), call it
            // for dest = src. value_is_class when src/dest are class wrappers.
            // Returns true if a defined-assignment call was emitted.
            bool try_call_struct_defined_assignment(ASR::Struct_t* struct_t,
                llvm::Value* dest, llvm::Value* src, llvm::Module* module,
                bool value_is_class);

        public:
            std::map<ASR::symbol_t*, llvm::Constant*> newclass2vtab;
            std::map<ASR::symbol_t*, llvm::Constant*> newclass2typeinfo;   // Contains type-info object pointer for each struct
            std::map<ASR::symbol_t*, llvm::Function*> newclass2copyfn;   // Contains the `_copy_<owner>_<type>` function for each struct
            std::map<ASR::symbol_t*, llvm::Function*> newclass2valuecopyfn;   // Contains the `_value_copy_<owner>_<type>` function for each struct
            std::map<std::string, llvm::Constant*> intrinsic_type_info;   // Contains type-info object pointer for each intrincic type and kind
            std::map<std::string, llvm::Constant*> intrinsic_type_vtab;
            std::map<std::string, llvm::Type*> intrinsic_type_vtabtype;
            std::map<ASR::symbol_t*, std::map<std::string, int64_t>> struct_vtab_function_offset;

            LLVMStruct(llvm::LLVMContext& context_, LLVMUtils* llvm_utils,
                     llvm::IRBuilder<>* builder, std::map<uint64_t, llvm::Function*>& llvm_symtab_fn_,
                      std::function<void(ASR::Struct_t*, llvm::Value*, ASR::ttype_t*, bool)> allocate_arr_mem_struct,
                      LLVMFinalize &finalizer_instance_);
    
            llvm::Constant* get_pointer_to_method(ASR::symbol_t* struct_sym, llvm::Module* module);
            llvm::Function* get_struct_copy_function(ASR::symbol_t* struct_sym, llvm::Module* module);
            llvm::Function* get_struct_value_copy_function(ASR::symbol_t* struct_sym, llvm::Module* module);
            void call_struct_copy(llvm::Value* vptr, llvm::Value* source,
                llvm::Value* destination, llvm::Value* finalize_dest,
                bool initialize_storage = false, bool defined_components = false);
            llvm::Function* get_Upoly_finalize_fn(ASR::Struct_t* struct_sym, llvm::Value* upoly_ptr);
            void store_class_vptr(ASR::symbol_t* struct_sym, llvm::Value* ptr, llvm::Module* module);
            void store_class_struct(ASR::Struct_t* class_sym, llvm::Value* class_ptr, llvm::Value* struct_ptr);
            void store_intrinsic_type_vptr(ASR::ttype_t* ttype, int kind, llvm::Value* ptr, llvm::Module* module);
            llvm::Constant* get_intrinsic_type_vptr(ASR::ttype_t* ttype, int kind, llvm::Module* module);

            void collect_vtable_function_impls(ASR::symbol_t* struct_sym,
                                            std::vector<llvm::Constant*>& impls,
                                            llvm::Module* module);

            // The vtable slot of `binding`, the binding a call through an
            // object of declared type `struct_sym` resolved to. The slot is
            // looked up in the type that declares the binding, so a binding
            // of an extension with the same name as an inaccessible private
            // one of an ancestor does not select the ancestor's slot.
            int64_t get_vtable_function_offset(ASR::symbol_t* struct_sym,
                                            ASR::StructMethodDeclaration_t* binding);

            void create_type_info_for_intrinsic_type(ASR::ttype_t* ttype,
                                            int kind, llvm::Module* module);
            void create_vtab_for_intrinsic_type(ASR::ttype_t* ttype,
                                            int kind, llvm::Module* module);

            void create_new_vtable_for_struct_type(ASR::symbol_t* struct_sym,
                                                llvm::Module* module);
            void create_type_info_for_struct(ASR::symbol_t* struct_sym,
                                            llvm::Module* module);
            // The type family of `struct_t` its type-info object names.
            llvm::Constant* get_type_family(ASR::Struct_t* struct_t,
                                            llvm::Module* module);

            llvm::Function* create_function_of_type(const std::string& prefix,
                ASR::symbol_t* struct_sym, llvm::FunctionType* type, llvm::Module* module);
            llvm::Function* define_allocate_struct_function(ASR::symbol_t* struct_sym, llvm::Module* module);
            void fill_allocate_struct_body(ASR::symbol_t* struct_sym, llvm::Function* func, llvm::Module* module);

            llvm::Function* define_struct_copy_function(ASR::symbol_t* struct_sym,
                                                        llvm::Module* module,
                                                        bool value_copy = false);
            void fill_struct_copy_body(ASR::symbol_t* struct_sym,
                                    llvm::Function* func,
                                    llvm::Module* module,
                                    bool value_copy = false);
            
            llvm::Function* define_intrinsic_type_copy_function(ASR::ttype_t* type, llvm::Module* module); 

            void fill_intrinsic_type_copy_body(ASR::ttype_t* type, llvm::Function* func, llvm::Module* module);

            llvm::Function* define_intrinsic_type_allocate_function(ASR::ttype_t* type, llvm::Module* module);

            void fill_intrinsic_type_allocate_body(ASR::ttype_t* type, llvm::Function* func, llvm::Module* module);

            // Allocate the member storage owned by the struct at `ptr` (array
            // descriptors, fixed-size character array buffers, ...), as done
            // for every newly created struct instance.
            void allocate_struct_members(ASR::Struct_t* struct_t, llvm::Value* ptr,
                ASR::ttype_t* struct_type) {
                allocate_struct_array_members(struct_t, ptr, struct_type, false);
            }

            void struct_deepcopy(ASR::expr_t* src_expr, llvm::Value* src, ASR::ttype_t* src_ty,
                ASR::ttype_t* dest_ty, llvm::Value* dest, llvm::Module* module,
                bool use_defined_assignment = false, llvm::Value* finalize_dest = nullptr);

            // Copy dimension descriptors, rank and offset from src to dest array descriptor.
            void copy_dimension_descriptors(
                llvm::Type* llvm_array_type, llvm::Value* src, llvm::Value* dest,
                llvm::Module* module);
            
            /**
             * Class => `{VTable*, struct_t*}`
             *@brief Creates a class structure based on passed ASR node `class_symbol`,
             *       to act as non-owner viewer variable.
             * Note : Corresponding VTable inserted.
             */
            llvm::Value* create_class_view(ASR::Struct_t* class_symbol, llvm::Value* viewed_struct,
                                           llvm::Value* vptr = nullptr);
            
            /**
             * Class Structure => `{VTable*, struct_t*}`
             * @brief Allocates memory for array of classes.
             *        Don't allocate consecutive class structures, instead allocate 1 class structure
             *        and insert consecutive allocated structs into the class structure along with single vtable.
             * @param allocated_subclass If provided, use this type for sizing the underlying data array and setting vptr
             */
            void allocate_array_of_classes(ASR::Struct_t* class_symbol, 
                [[maybe_unused]] ASR::StructType_t* struct_type, llvm::Value* array_data_ptr,
                llvm::Value* size, ASR::symbol_t* allocated_subclass = nullptr, bool realloc = false);

            void allocate_array_of_unlimited_polymorphic_type(
                ASR::Struct_t* class_symbol, ASR::StructType_t* struct_type,
                llvm::Value* array_data_ptr, llvm::Value* size,
                ASR::ttype_t* alloc_type, bool realloc, llvm::Module* module,
                llvm::Value* string_len = nullptr);
            /**
             * Description : Invoke a call to struct's FINAL procedure
             * Details :-
             * - Loop on struct's m_member looking for final function with rank-0
             * - Invoke a call to it
             * @param ptr llvm SSA to struct (struct_name*)
             * @param ty  type of the struct
             * @param struct_sym struct symbol of targetted symbol
             * NOTICE : It doesn't handle arrays
            */
            void call_struct_finalize_fn(llvm::Value* ptr, ASR::ttype_t* ty, ASR::Struct_t* struct_sym);

            // call_struct_finalize_fn if the i1 `cond` is true.
            void call_struct_finalize_fn_if(llvm::Value* cond, llvm::Value* ptr,
                ASR::ttype_t* ty, ASR::Struct_t* struct_sym);

            // Finalize an allocated derived-type array descriptor's elements
            // (calling FINAL procedures when `finalize_dest` is true), free
            // nested allocatable members, and free `data`.
            void destroy_allocated_struct_array_data(llvm::Value* desc,
                llvm::Value* data, ASR::ttype_t* arr_ty,
                ASR::Struct_t* struct_sym, llvm::Value* finalize_dest);
    };

    class LLVMTuple {
        private:

            llvm::LLVMContext& context;
            LLVMUtils* llvm_utils;
            llvm::IRBuilder<>* builder;

            std::map<std::string, std::pair<llvm::Type*, size_t>> typecode2tupletype;

        public:

            LLVMTuple(llvm::LLVMContext& context_,
                      LLVMUtils* llvm_utils,
                      llvm::IRBuilder<>* builder);

            llvm::Type* get_tuple_type(std::string& type_code,
                                       std::vector<llvm::Type*>& el_types);

            void tuple_init(ASR::expr_t* tuple_expr, llvm::Value* llvm_tuple, std::vector<llvm::Value*>& values,
                            ASR::Tuple_t* tuple_type, llvm::Module* module);

            llvm::Value* read_item(llvm::Value* llvm_tuple, ASR::Tuple_t* tuple_type,
                                   size_t pos, bool get_pointer=false);

            llvm::Value* read_item_using_pos_value(llvm::Type* el_type, llvm::Value* llvm_tuple, ASR::Tuple_t* tuple_type, llvm::Value* pos,
                                   bool get_pointer=false);

            llvm::Value* read_item_using_pos(llvm::Type* el_type, llvm::Value* llvm_tuple, ASR::Tuple_t* tuple_type, size_t pos,
                                   bool get_pointer=false);

            void tuple_deepcopy(ASR::expr_t* tuple_expr, llvm::Value* src, llvm::Value* dest,
                                ASR::Tuple_t* type_code, llvm::Module* module);

            llvm::Value* check_tuple_equality(llvm::Value* t1, llvm::Value* t2,
                ASR::Tuple_t* tuple_type, llvm::LLVMContext& context,
                llvm::IRBuilder<>* builder, llvm::Module* module);

            llvm::Value* check_tuple_inequality(llvm::Value* t1, llvm::Value* t2,
                ASR::Tuple_t* tuple_type, llvm::LLVMContext& context,
                llvm::IRBuilder<>* builder, llvm::Module* module, int8_t overload_id);

            void concat(ASR::expr_t* tuple_1_expr, llvm::Value* t1, llvm::Value* t2, ASR::Tuple_t* tuple_type_1,
                        ASR::Tuple_t* tuple_type_2, llvm::Value* concat_tuple,
                        ASR::Tuple_t* concat_tuple_type, llvm::Module* module);
    };

    class LLVMDictInterface {

        protected:

            llvm::LLVMContext& context;
            LLVMUtils* llvm_utils;
            llvm::IRBuilder<>* builder;
            llvm::AllocaInst *pos_ptr, *is_key_matching_var;
            llvm::AllocaInst *idx_ptr, *hash_iter, *hash_value;
            llvm::AllocaInst *polynomial_powers;
            llvm::AllocaInst *chain_itr, *chain_itr_prev;
            llvm::AllocaInst *old_capacity, *old_key_value_pairs, *old_key_mask;
            llvm::AllocaInst *old_occupancy, *old_number_of_buckets_filled;
            llvm::AllocaInst *src_itr, *dest_itr, *next_ptr, *copy_itr;
            llvm::Value *tmp_value_ptr;

            std::map<std::pair<std::string, std::string>,
                     std::tuple<llvm::Type*, std::pair<int32_t, int32_t>,
                                std::pair<llvm::Type*, llvm::Type*>>> typecode2dicttype;

        public:

            bool is_dict_present_;

            LLVMDictInterface(
                llvm::LLVMContext& context_,
                LLVMUtils* llvm_utils,
                llvm::IRBuilder<>* builder);

            virtual
            llvm::Type* get_dict_type(std::string key_type_code, std::string value_type_code,
                int32_t key_type_size, int32_t value_type_size,
                llvm::Type* key_type, llvm::Type* value_type) = 0;

            virtual
            void dict_init(ASR::Dict_t* dict_type, llvm::Value* dict, llvm::Module* module, size_t initial_capacity) = 0;

            virtual
            llvm::Value* get_key_list(llvm::Type* type, llvm::Value* dict) = 0;

            virtual
            llvm::Value* get_value_list(llvm::Type* type, llvm::Value* dict) = 0;

            virtual
            llvm::Value* get_pointer_to_occupancy(llvm::Type* type, llvm::Value* dict) = 0;

            virtual
            llvm::Value* get_pointer_to_capacity_using_type(ASR::ttype_t* key_type, ASR::ttype_t* value_type, llvm::Value* dict) = 0;

            virtual
            llvm::Value* get_string_hash(llvm::Value* capacity, llvm::Value* key);

            virtual
            llvm::Value* get_descriptor_string_hash(llvm::Value* capacity, llvm::Value* key, ASR::String_t* type);

            virtual
            llvm::Value* get_key_hash(llvm::Value* capacity, llvm::Value* key,
                ASR::ttype_t* key_asr_type, llvm::Module* module);

            virtual
            void resolve_collision_for_write(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key_hash,
                llvm::Value* key, llvm::Value* value,
                llvm::Module* module, ASR::ttype_t* key_asr_type,
                ASR::ttype_t* value_asr_type) = 0;

            virtual
            llvm::Value* resolve_collision_for_read(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key_hash,
                llvm::Value* key, llvm::Module* module,
                ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type) = 0;

            virtual
            llvm::Value* resolve_collision_for_read_with_bound_check(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key_hash,
                llvm::Value* key, llvm::Module* module,
                ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type) = 0;

            virtual
            llvm::Value* resolve_collision_for_read_with_default(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key_hash,
                llvm::Value* key, llvm::Module* module,
                ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type, llvm::Value* def_value) = 0;

            virtual
            void rehash(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Module* module,
                ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type) = 0;

            virtual
            void rehash_all_at_once_if_needed(ASR::expr_t* dict_expr, llvm::Value* dict,
                llvm::Module* module,
                ASR::ttype_t* key_asr_type,
                ASR::ttype_t* value_asr_type) = 0;

            virtual
            void write_item(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key,
                llvm::Value* value, llvm::Module* module,
                ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type);

            virtual
            llvm::Value* read_item(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key,
                llvm::Module* module, ASR::Dict_t* dict_type, bool enable_bounds_checking,
                bool get_pointer=false) = 0;

            virtual
            llvm::Value* get_item(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key,
                llvm::Module* module, ASR::Dict_t* dict_type, llvm::Value* def_value,
                bool get_pointer=false) = 0;

            virtual
            llvm::Value* pop_item(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key,
                llvm::Module* module, ASR::Dict_t* dict_type,
                bool get_pointer=false) = 0;


            virtual
            void dict_deepcopy(ASR::expr_t* src_expr, llvm::Value* src, llvm::Value* dest,
                ASR::Dict_t* dict_type, llvm::Module* module) = 0;

            virtual
            void free_data(ASR::Dict_t* dict_type, llvm::Value* dict, llvm::Module* module) = 0;

            virtual
            llvm::Value* len(llvm::Type* type, llvm::Value* dict) = 0;

            virtual
            bool is_dict_present();

            virtual
            void set_is_dict_present(bool value);

            virtual
            void get_elements_list(ASR::expr_t* expr, llvm::Value* dict,
                llvm::Value* elements_list, ASR::ttype_t* key_asr_type,
                ASR::ttype_t* value_asr_type, llvm::Module* module,
                bool key_or_value) = 0;

            virtual ~LLVMDictInterface() = 0;

    };

    class LLVMDict: public LLVMDictInterface {

        public:

            LLVMDict(llvm::LLVMContext& context_,
                     LLVMUtils* llvm_utils,
                     llvm::IRBuilder<>* builder);

            llvm::Type* get_dict_type(std::string key_type_code, std::string value_type_code,
                int32_t key_type_size, int32_t value_type_size,
                llvm::Type* key_type, llvm::Type* value_type);

            void dict_init(ASR::Dict_t* dict_type, llvm::Value* dict, llvm::Module* module, size_t initial_capacity);

            llvm::Value* get_key_list(llvm::Type* type, llvm::Value* dict);

            llvm::Value* get_value_list(llvm::Type* type, llvm::Value* dict);

            llvm::Value* get_pointer_to_occupancy(llvm::Type* type, llvm::Value* dict);

            llvm::Value* get_pointer_to_occupancy_using_type(ASR::ttype_t* key_type, ASR::ttype_t* value_type, llvm::Value* dict);

            llvm::Value* get_pointer_to_capacity_using_type(ASR::ttype_t* key_type, ASR::ttype_t* value_type, llvm::Value* dict);

            virtual
            void resolve_collision(ASR::expr_t* dict_expr, llvm::Value* capacity, llvm::Value* key_hash,
                                llvm::Value* key, llvm::Value* key_list,
                                llvm::Value* key_mask, llvm::Module* module,
                                ASR::ttype_t* key_asr_type, bool for_read=false);

            void resolve_collision_for_write(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key_hash,
                                          llvm::Value* key, llvm::Value* value,
                                          llvm::Module* module, ASR::ttype_t* key_asr_type,
                                          ASR::ttype_t* value_asr_type);

            void _check_key_present_or_default(ASR::expr_t* dict_expr, llvm::Module* module, llvm::Value *key, llvm::Value *key_list,
                ASR::ttype_t* key_asr_type, llvm::Value *value_list, ASR::ttype_t* value_asr_type, llvm::Value *pos,
                llvm::Value *def_value, llvm::Value* &result);

            llvm::Value* resolve_collision_for_read(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key_hash,
                                                 llvm::Value* key, llvm::Module* module,
                                                 ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type);

            llvm::Value* resolve_collision_for_read_with_bound_check(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key_hash,
                                                 llvm::Value* key, llvm::Module* module,
                                                 ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type);

            llvm::Value* resolve_collision_for_read_with_default(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key_hash,
                                                 llvm::Value* key, llvm::Module* module,
                                                 ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type,
                                                 llvm::Value* def_value);

            void rehash(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Module* module,
                        ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type);

            void rehash_all_at_once_if_needed(ASR::expr_t* dict_expr, llvm::Value* dict,
                                              llvm::Module* module,
                                              ASR::ttype_t* key_asr_type,
                                              ASR::ttype_t* value_asr_type);

            llvm::Value* read_item(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key,
                                   llvm::Module* module, ASR::Dict_t* key_asr_type, bool enable_bounds_checking,
                                   bool get_pointer=false);

            llvm::Value* get_item(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key,
                                   llvm::Module* module, ASR::Dict_t* key_asr_type, llvm::Value* def_value,
                                   bool get_pointer=false);

            llvm::Value* pop_item(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key,
                                   llvm::Module* module, ASR::Dict_t* dict_type,
                                   bool get_pointer=false);

            virtual
            llvm::Value* get_pointer_to_keymask(ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type, llvm::Value* dict);

            void dict_deepcopy(ASR::expr_t* src_expr, llvm::Value* src, llvm::Value* dest,
                ASR::Dict_t* dict_type, llvm::Module* module);

            void free_data(ASR::Dict_t* dict_type, llvm::Value* dict, llvm::Module* module);

            llvm::Value* len(llvm::Type* type, llvm::Value* dict);

            void get_elements_list(ASR::expr_t* expr, llvm::Value* dict,
                llvm::Value* elements_list, ASR::ttype_t* key_asr_type,
                ASR::ttype_t* value_asr_type, llvm::Module* module,
                bool key_or_value);

            virtual ~LLVMDict();
    };

    class LLVMDictOptimizedLinearProbing: public LLVMDict {

        public:

            LLVMDictOptimizedLinearProbing(llvm::LLVMContext& context_,
                                    LLVMUtils* llvm_utils,
                                    llvm::IRBuilder<>* builder);

            void resolve_collision(ASR::expr_t* dict_expr, llvm::Value* capacity, llvm::Value* key_hash,
                                llvm::Value* key, llvm::Value* key_list,
                                llvm::Value* key_mask, llvm::Module* module,
                                ASR::ttype_t* key_asr_type, bool for_read=false);

            void resolve_collision_for_write(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key_hash,
                                            llvm::Value* key, llvm::Value* value,
                                            llvm::Module* module, ASR::ttype_t* key_asr_type,
                                            ASR::ttype_t* value_asr_type);

            llvm::Value* resolve_collision_for_read(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key_hash,
                                                    llvm::Value* key, llvm::Module* module,
                                                    ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type);

            llvm::Value* resolve_collision_for_read_with_bound_check(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key_hash,
                                                    llvm::Value* key, llvm::Module* module,
                                                    ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type);

            llvm::Value* resolve_collision_for_read_with_default(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key_hash,
                                                    llvm::Value* key, llvm::Module* module,
                                                    ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type,
                                                    llvm::Value *def_value);

            virtual ~LLVMDictOptimizedLinearProbing();

    };

    class LLVMDictSeparateChaining: public LLVMDictInterface {

        protected:

            std::map<std::pair<std::string, std::string>, llvm::Type*> typecode2kvstruct;
    
            llvm::Value* get_pointer_to_number_of_filled_buckets_using_type(ASR::ttype_t* key_type, 
                ASR::ttype_t* value_type, llvm::Value* dict);

            llvm::Value* get_pointer_to_key_value_pairs_using_type(ASR::ttype_t* key_type, 
                ASR::ttype_t* value_type, llvm::Value* dict);

            llvm::Value* get_pointer_to_rehash_flag_using_type(ASR::ttype_t* key_type, 
                ASR::ttype_t* value_type, llvm::Value* dict);

            void deepcopy_key_value_pair_linked_list(ASR::expr_t* src_expr, llvm::Value* srci, llvm::Value* desti,
                llvm::Value* dest_key_value_pairs, ASR::Dict_t* dict_type, llvm::Module* module);

            void write_key_value_pair_linked_list(ASR::expr_t* dict_expr, llvm::Value* kv_ll, llvm::Value* dict,
                llvm::Value* capacity, ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type, llvm::Module* module);

            void resolve_collision(ASR::expr_t* dict_expr, llvm::Value* capacity, llvm::Value* key_hash,
                llvm::Value* key, llvm::Value* key_value_pair_linked_list,
                llvm::Type* kv_pair_type, llvm::Value* key_mask,
                llvm::Module* module, ASR::ttype_t* key_asr_type);

            void dict_init_given_initial_capacity(ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type, llvm::Value* dict, 
                llvm::Module* module, llvm::Value* initial_capacity);

        public:

            llvm::Type* get_key_value_pair_type(std::string key_type_code, std::string value_type_code);

            llvm::Type* get_key_value_pair_type(ASR::ttype_t* key_asr_type, ASR::ttype_t* value_pair_type);

            LLVMDictSeparateChaining(
                llvm::LLVMContext& context_,
                LLVMUtils* llvm_utils_,
                llvm::IRBuilder<>* builder_);

            llvm::Type* get_dict_type(std::string key_type_code, std::string value_type_code,
                int32_t key_type_size, int32_t value_type_size,
                llvm::Type* key_type, llvm::Type* value_type);

            void dict_init(ASR::Dict_t* dict_type, llvm::Value* dict, llvm::Module* module, size_t initial_capacity);

            llvm::Value* get_key_list(llvm::Type* type, llvm::Value* dict);

            llvm::Value* get_value_list(llvm::Type* type, llvm::Value* dict);

            llvm::Value* get_pointer_to_occupancy(llvm::Type* type, llvm::Value* dict);

            llvm::Value* get_pointer_to_occupancy_using_type(ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type, llvm::Value* dict);

            llvm::Value* get_pointer_to_capacity(llvm::Type* type, llvm::Value* dict);

            llvm::Value* get_pointer_to_capacity_using_type(ASR::ttype_t* key_type, ASR::ttype_t* value_type, llvm::Value* dict);

            void resolve_collision_for_write(
                ASR::expr_t* dict_expr,
                llvm::Value* dict,
                llvm::Value* key_hash,
                llvm::Value* key,
                llvm::Value* value,
                llvm::Module* module,
                ASR::ttype_t* key_asr_type,
                ASR::ttype_t* value_asr_type);

            llvm::Value* resolve_collision_for_read(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key_hash,
                llvm::Value* key, llvm::Module* module,
                ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type);

            llvm::Value* resolve_collision_for_read_with_bound_check(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key_hash,
                llvm::Value* key, llvm::Module* module,
                ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type);

            llvm::Value* resolve_collision_for_read_with_default(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key_hash,
                llvm::Value* key, llvm::Module* module,
                ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type,
                llvm::Value* def_value);

            void rehash(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Module* module,
                ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type);

            void rehash_all_at_once_if_needed(ASR::expr_t* dict_expr, llvm::Value* dict,
                llvm::Module* module,
                ASR::ttype_t* key_asr_type,
                ASR::ttype_t* value_asr_type);

            llvm::Value* read_item(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key,
                llvm::Module* module, ASR::Dict_t* dict_type, bool enable_bounds_checking,
                bool get_pointer=false);

            llvm::Value* get_item(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key,
                llvm::Module* module, ASR::Dict_t* dict_type, llvm::Value* def_value,
                bool get_pointer=false);

            llvm::Value* pop_item(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key,
                llvm::Module* module, ASR::Dict_t* dict_type,
                bool get_pointer=false);

            llvm::Value* get_pointer_to_keymask(ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type, llvm::Value* dict);

            void dict_deepcopy(ASR::expr_t* src_expr, llvm::Value* src, llvm::Value* dest,
                ASR::Dict_t* dict_type, llvm::Module* module);

            void free_data(ASR::Dict_t* dict_type, llvm::Value* dict, llvm::Module* module);

            llvm::Value* len(llvm::Type* type, llvm::Value* dict);

            void get_elements_list(ASR::expr_t* expr, llvm::Value* dict,
                llvm::Value* elements_list, ASR::ttype_t* key_asr_type,
                ASR::ttype_t* value_asr_type, llvm::Module* module,
                bool key_or_value);

            virtual ~LLVMDictSeparateChaining();

    };

    class LLVMSetInterface {

        protected:

            llvm::LLVMContext& context;
            LLVMUtils* llvm_utils;
            llvm::IRBuilder<>* builder;
            llvm::AllocaInst *pos_ptr, *is_el_matching_var;
            llvm::AllocaInst *idx_ptr, *hash_iter, *hash_value;
            llvm::AllocaInst *polynomial_powers;
            llvm::AllocaInst *chain_itr, *chain_itr_prev;
            llvm::AllocaInst *old_capacity, *old_elems, *old_el_mask;
            llvm::AllocaInst *old_occupancy, *old_number_of_buckets_filled;
            llvm::AllocaInst *src_itr, *dest_itr, *next_ptr, *copy_itr;

            std::map<std::string, std::tuple<llvm::Type*, int32_t, llvm::Type*>> typecode2settype;

        public:

            bool is_set_present_;

            LLVMSetInterface(
                llvm::LLVMContext& context_,
                LLVMUtils* llvm_utils,
                llvm::IRBuilder<>* builder);

            virtual
            llvm::Type* get_set_type(std::string type_code,
                int32_t type_size, llvm::Type* el_type) = 0;

            virtual
            void set_init(std::string type_code, llvm::Value* set,
                llvm::Module* module, size_t initial_capacity) = 0;

            virtual
            llvm::Value* get_el_list(llvm::Type* type, llvm::Value* set) = 0;

            virtual
            llvm::Value* get_pointer_to_occupancy(llvm::Type* type, llvm::Value* set) = 0;

            virtual
            llvm::Value* get_pointer_to_capacity_using_type(llvm::Type* el_list_type, llvm::Value* set) = 0;

            virtual
            llvm::Value* get_pointer_to_occupancy_using_type(llvm::Type* set_type, llvm::Value* set) = 0;

            virtual
            llvm::Value* get_pointer_to_capacity_using_typecode(std::string& type_code, llvm::Value* set) = 0;

            llvm::Value* get_el_hash(llvm::Value* capacity, llvm::Value* el,
                ASR::ttype_t* el_asr_type, llvm::Module* module);

            virtual
            void resolve_collision_for_write(
                ASR::expr_t* set_expr, llvm::Value* set, llvm::Value* el_hash, llvm::Value* el,
                llvm::Module* module, ASR::ttype_t* el_asr_type) = 0;

            virtual
            void rehash(
                ASR::expr_t* set_expr, llvm::Value* set, llvm::Module* module, ASR::ttype_t* el_asr_type) = 0;

            virtual
            void rehash_all_at_once_if_needed(
                ASR::expr_t* set_expr, llvm::Value* set, llvm::Module* module, ASR::ttype_t* el_asr_type) = 0;

            virtual
            void write_item(
                ASR::expr_t* set_expr, llvm::Value* set, llvm::Value* el,
                llvm::Module* module, ASR::ttype_t* el_asr_type);

            virtual
            void resolve_collision_for_read_with_bound_check(
                llvm::Value* set, llvm::Value* el_hash, llvm::Value* el,
                llvm::Module* module, ASR::ttype_t* el_asr_type) = 0;

            virtual
            void remove_item(
                llvm::Value* set, llvm::Value* el,
                llvm::Module* module, ASR::ttype_t* el_asr_type) = 0;

            virtual
            void set_deepcopy(
                ASR::expr_t* set_expr, llvm::Value* src, llvm::Value* dest,
                ASR::Set_t* set_type, llvm::Module* module) = 0;

            virtual
            void free_data(std::string& el_type_code, llvm::Value* set, llvm::Module* module) = 0;

            virtual
            llvm::Value* len(llvm::Type* type, llvm::Value* set);

            virtual
            bool is_set_present();

            virtual
            void set_is_set_present(bool value);

            virtual ~LLVMSetInterface() = 0;

    };

    class LLVMSetLinearProbing: public LLVMSetInterface {

        public:

            LLVMSetLinearProbing(
                llvm::LLVMContext& context_,
                LLVMUtils* llvm_utils,
                llvm::IRBuilder<>* builder);

            llvm::Type* get_set_type(
                std::string type_code,
                int32_t type_size, llvm::Type* el_type);

            void set_init(std::string type_code, llvm::Value* set,
                llvm::Module* module, size_t initial_capacity);

            llvm::Value* get_el_list(llvm::Type* type, llvm::Value* set);

            llvm::Value* get_pointer_to_occupancy(llvm::Type* type, llvm::Value* set);

            llvm::Value* get_pointer_to_capacity_using_type(llvm::Type* el_list_type, llvm::Value* set);

            llvm::Value* get_pointer_to_mask(llvm::Type* type, llvm::Value* set);

            llvm::Value* get_pointer_to_occupancy_using_type(llvm::Type* set_type, llvm::Value* set);

            llvm::Value* get_pointer_to_capacity_using_typecode(std::string& type_code, llvm::Value* set);

            void resolve_collision(
                llvm::Value* capacity, llvm::Value* el_hash,
                llvm::Value* el, llvm::Value* el_list,
                llvm::Value* el_mask, llvm::Module* module,
                ASR::ttype_t* el_asr_type, bool for_read=false);

            void resolve_collision_for_write(
                ASR::expr_t* set_expr, llvm::Value* set, llvm::Value* el_hash, llvm::Value* el,
                llvm::Module* module, ASR::ttype_t* el_asr_type);

            void rehash(
                ASR::expr_t* set_expr, llvm::Value* set, llvm::Module* module, ASR::ttype_t* el_asr_type);

            void rehash_all_at_once_if_needed(
                ASR::expr_t* set_expr, llvm::Value* set, llvm::Module* module, ASR::ttype_t* el_asr_type);

            void resolve_collision_for_read_with_bound_check(
                llvm::Value* set, llvm::Value* el_hash, llvm::Value* el,
                llvm::Module* module, ASR::ttype_t* el_asr_type);

            void remove_item(
                llvm::Value* set, llvm::Value* el,
                llvm::Module* module, ASR::ttype_t* el_asr_type);

            void set_deepcopy(
                ASR::expr_t* set_expr, llvm::Value* src, llvm::Value* dest,
                ASR::Set_t* set_type, llvm::Module* module);

            void free_data(std::string& el_type_code, llvm::Value* set, llvm::Module* module);

            ~LLVMSetLinearProbing();
    };

    class LLVMSetSeparateChaining: public LLVMSetInterface {

        protected:

            std::map<std::string, llvm::Type*> typecode2elstruct;

            llvm::Value* get_pointer_to_number_of_filled_buckets(llvm::Type* type, llvm::Value* set);

            llvm::Value* get_pointer_to_elems(llvm::Type* type, llvm::Value* set);

            llvm::Value* get_pointer_to_rehash_flag(llvm::Type* type, llvm::Value* set);

            void set_init_given_initial_capacity(std::string el_type_code,
                llvm::Value* set, llvm::Module* module, llvm::Value* initial_capacity);

            void resolve_collision(
                llvm::Value* el_hash, llvm::Value* el, llvm::Value* el_linked_list,
                llvm::Type* el_struct_type, llvm::Value* el_mask,
                llvm::Module* module, ASR::ttype_t* el_asr_type);

            void write_el_linked_list(
                ASR::expr_t* set_expr, llvm::Value* el_ll, llvm::Value* set, llvm::Value* capacity,
                ASR::ttype_t* m_el_type, llvm::Module* module);

            void deepcopy_el_linked_list(
                ASR::expr_t* set_expr, llvm::Value* srci, llvm::Value* desti, llvm::Value* dest_elems,
                ASR::Set_t* set_type, llvm::Module* module);

        public:

            LLVMSetSeparateChaining(
                llvm::LLVMContext& context_,
                LLVMUtils* llvm_utils,
                llvm::IRBuilder<>* builder);

            llvm::Type* get_set_type(
                std::string type_code,
                int32_t type_size, llvm::Type* el_type);

            void set_init(std::string type_code, llvm::Value* set,
                llvm::Module* module, size_t initial_capacity);

            llvm::Value* get_el_list(llvm::Type* type, llvm::Value* set);

            llvm::Value* get_pointer_to_occupancy(llvm::Type* type, llvm::Value* set);

            llvm::Value* get_pointer_to_capacity_using_type(llvm::Type* el_list_type, llvm::Value* set);

            llvm::Value* get_pointer_to_mask(llvm::Type* type, llvm::Value* set);


            llvm::Value* get_pointer_to_occupancy_using_type(llvm::Type* set_type, llvm::Value* set);

            llvm::Value* get_pointer_to_capacity_using_typecode(std::string& type_code, llvm::Value* set);

            void resolve_collision_for_write(
                ASR::expr_t* set_expr, llvm::Value* set, llvm::Value* el_hash, llvm::Value* el,
                llvm::Module* module, ASR::ttype_t* el_asr_type);

            void rehash(
                ASR::expr_t* set_expr, llvm::Value* set, llvm::Module* module, ASR::ttype_t* el_asr_type);

            void rehash_all_at_once_if_needed(
                ASR::expr_t* set_expr, llvm::Value* set, llvm::Module* module, ASR::ttype_t* el_asr_type);

            void resolve_collision_for_read_with_bound_check(
                llvm::Value* set, llvm::Value* el_hash, llvm::Value* el,
                llvm::Module* module, ASR::ttype_t* el_asr_type);

            void remove_item(
                llvm::Value* set, llvm::Value* el,
                llvm::Module* module, ASR::ttype_t* el_asr_type);

            void set_deepcopy(
                ASR::expr_t* set_expr, llvm::Value* src, llvm::Value* dest,
                ASR::Set_t* set_type, llvm::Module* module);

            void free_data(std::string& el_type_code, llvm::Value* set, llvm::Module* module);

            ~LLVMSetSeparateChaining();
    };

} // namespace LCompilers

#endif // LFORTRAN_LLVM_UTILS_H
