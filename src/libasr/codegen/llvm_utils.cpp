#include "libasr/asr.h"
#include <libasr/codegen/llvm_utils.h>
#include <libasr/codegen/llvm_array_utils.h>
#include <libasr/asr_utils.h>
#include <libasr/string_utils.h>
#include <libasr/codegen/llvm_compat.h>
#include <llvm/Analysis/ValueTracking.h>
#include <llvm/IR/MDBuilder.h>
#include <llvm/IR/Operator.h>
#include <llvm/IR/IntrinsicInst.h>
#include <llvm/Config/llvm-config.h>
#if LLVM_VERSION_MAJOR >= 17
#include <llvm/TargetParser/Host.h>
#include <llvm/TargetParser/Triple.h>
#else
#include <llvm/ADT/Triple.h>
#include <llvm/Support/Host.h>
#endif
#include <llvm/Support/raw_ostream.h>
#include <llvm/Transforms/Utils/Local.h>

namespace LCompilers {

    static bool lazy_allocator_enabled(const CompilerOptions &options) {
        return options.po.fast && !options.po.coarray &&
            !options.po.gpu_offload_metal && !options.po.gpu_offload_cuda;
    }

    namespace LLVM {

        static bool memory_debug_enabled = false;

        llvm::MaybeAlign known_underalignment(llvm::Type *type,
                llvm::Value *address, const llvm::DataLayout &data_layout) {
            if (!type->isSized()) {
                return llvm::MaybeAlign();
            }
            // Only restrict alignment when accessing storage rooted in a local
            // alloca or global (e.g. COMMON / EQUIVALENCE byte buffers). Normal
            // heap pointers, loaded data pointers, and dummy arguments carry
            // natural ABI alignment for their element type.
#if LLVM_VERSION_MAJOR >= 12
            const llvm::Value *obj = llvm::getUnderlyingObject(address);
#else
            const llvm::Value *obj = llvm::GetUnderlyingObject(address, data_layout);
#endif
            if (!llvm::isa<llvm::GlobalVariable>(obj) &&
                    !llvm::isa<llvm::AllocaInst>(obj)) {
                return llvm::MaybeAlign();
            }
            // Also for the address of a variable allocated here: it has the
            // alignment of the variable's type, which need not be that of
            // the type accessed through it.
#if LLVM_VERSION_MAJOR >= 11
            llvm::Align known = llvm::getKnownAlignment(address, data_layout);
            if (known >= data_layout.getABITypeAlign(type)) {
                return llvm::MaybeAlign();
            }
            return known;
#else
            unsigned known = llvm::getKnownAlignment(address, data_layout);
            if (known >= data_layout.getABITypeAlignment(type)) {
                return llvm::MaybeAlign();
            }
            return llvm::MaybeAlign(known);
#endif
        }

        void align_stack_array(llvm::Value *ptr,
                const llvm::DataLayout &data_layout) {
            llvm::AllocaInst *alloca = llvm::dyn_cast<llvm::AllocaInst>(ptr);
            if (alloca == nullptr) {
                return;
            }
            constexpr uint64_t stack_array_alignment = 16;
            uint64_t size = data_layout.getTypeAllocSize(
                alloca->getAllocatedType());
#if LLVM_VERSION_MAJOR >= 11
            uint64_t alignment = alloca->getAlign().value();
#else
            uint64_t alignment = alloca->getAlignment();
#endif
            if (size >= stack_array_alignment
                    && alignment < stack_array_alignment) {
                alloca->setAlignment(llvm::Align(stack_array_alignment));
            }
        }

        llvm::Value* CreateStore(llvm::IRBuilder<> &builder, llvm::Value *x, llvm::Value *y) {
            LCOMPILERS_ASSERT(y->getType()->isPointerTy());
            if (llvm::MaybeAlign alignment = known_underalignment(x->getType(), y,
                    builder.GetInsertBlock()->getModule()->getDataLayout())) {
                return builder.CreateAlignedStore(x, y, alignment);
            }
            return builder.CreateStore(x, y);
        }

        static const char* get_allocator_function_name() {
            return use_memory_debug()
                ? "_lfortran_get_compiler_mem_dbg_allocator"
                : "_lfortran_get_default_allocator";
        }

        llvm::Value* get_allocator(llvm::LLVMContext &context,
                llvm::Module &module, llvm::IRBuilder<> &builder) {
            llvm::Type* i8_ptr_type = llvm::Type::getInt8Ty(context)->getPointerTo();
            std::string func_name = get_allocator_function_name();
            llvm::Function *fn = LLVM::get_or_declare_function(module, func_name,
                i8_ptr_type, {});
            return builder.CreateCall(fn, {});
        }

        void set_memory_debug(bool state) {
            memory_debug_enabled = state;
        }

        bool use_memory_debug() {
            return memory_debug_enabled;
        }

        llvm::Value* lfortran_malloc(llvm::LLVMContext &context, llvm::Module &module,
                llvm::IRBuilder<> &builder, llvm::Value* arg_size) {
            std::string func_name = "_lfortran_malloc_alloc";
            arg_size = builder.CreateSExt(arg_size, llvm::Type::getInt64Ty(context));
            llvm::Type* i8_ptr_type = llvm::Type::getInt8Ty(context)->getPointerTo();
            llvm::Function *fn = LLVM::get_or_declare_function(module, func_name,
                    i8_ptr_type, {
                        i8_ptr_type,
                        llvm::Type::getInt64Ty(context)
                    });
            llvm::Value* allocator = get_allocator(context, module, builder);
            return builder.CreateCall(fn, {allocator, arg_size});
        }

        llvm::Value* lfortran_malloc_alloc(llvm::LLVMContext &context, llvm::Module &module,
                llvm::IRBuilder<> &builder, llvm::Value* allocator, llvm::Value* arg_size) {
            std::string func_name = "_lfortran_malloc_alloc";
            arg_size = builder.CreateSExt(arg_size, llvm::Type::getInt64Ty(context));
            llvm::Function *fn = LLVM::get_or_declare_function(module, func_name,
                    llvm::Type::getInt8Ty(context)->getPointerTo(), {
                        llvm::Type::getInt8Ty(context)->getPointerTo(),
                        llvm::Type::getInt64Ty(context)
                    });
            return builder.CreateCall(fn, {allocator, arg_size});
        }
        /* 
            -- Handles Allocation Of Strings --

        * Makes sure to allocate a minimum length of `1`.

            --> USE THIS WHEN LENGTH IS RUNTIME <--
        * CompileTime length should be handled at compile-time + call `malloc` directly
        */
        llvm::Value* lfortran_string_malloc(llvm::LLVMContext &context, llvm::Module &module,
                llvm::IRBuilder<> &builder, llvm::Value* arg_size) {
            std::string func_name = "_lfortran_string_malloc_alloc";
            arg_size = builder.CreateSExt(arg_size, llvm::Type::getInt64Ty(context));
            llvm::Type* i8_ptr_type = llvm::Type::getInt8Ty(context)->getPointerTo();
            llvm::Function *fn = LLVM::get_or_declare_function(module, func_name,
                    i8_ptr_type, {
                        i8_ptr_type,
                        llvm::Type::getInt64Ty(context)
                    });
            llvm::Value* allocator = get_allocator(context, module, builder);
            return builder.CreateCall(fn, {allocator, arg_size});
        }

        llvm::Value* lfortran_calloc(llvm::LLVMContext &context, llvm::Module &module,
                llvm::IRBuilder<> &builder, llvm::Value* count, llvm::Value* type_size) {
            std::string func_name = "_lfortran_calloc_alloc";
            llvm::Type* i8_ptr_type = llvm::Type::getInt8Ty(context)->getPointerTo();
            llvm::Function *fn = LLVM::get_or_declare_function(module, func_name,
                    i8_ptr_type, {
                        i8_ptr_type,
                        llvm::Type::getInt64Ty(context),
                        llvm::Type::getInt64Ty(context)
                    });
            llvm::Value* allocator = get_allocator(context, module, builder);
            count     = builder.CreateSExt(count, llvm::Type::getInt64Ty(context));
            type_size = builder.CreateSExt(type_size, llvm::Type::getInt64Ty(context));
            return builder.CreateCall(fn, {allocator, count, type_size});
        }

        llvm::Value* lfortran_realloc(llvm::LLVMContext &context, llvm::Module &module,
                llvm::IRBuilder<> &builder, llvm::Value* ptr, llvm::Value* arg_size) {
            std::string func_name = "_lfortran_realloc_alloc";
            llvm::Type* i8_ptr_type = llvm::Type::getInt8Ty(context)->getPointerTo();
            llvm::Function *fn = LLVM::get_or_declare_function(module, func_name,
                    i8_ptr_type, {
                        i8_ptr_type,
                        i8_ptr_type,
                        llvm::Type::getInt64Ty(context)
                    });
            llvm::Value* allocator = get_allocator(context, module, builder);
            return builder.CreateCall(fn, {
                allocator,
                builder.CreateBitCast(ptr, llvm::Type::getInt8Ty(context)->getPointerTo()),
                builder.CreateSExt(arg_size, llvm::Type::getInt64Ty(context))
            });
        }

        llvm::Value* lfortran_realloc_alloc(llvm::LLVMContext &context, llvm::Module &module,
                llvm::IRBuilder<> &builder, llvm::Value* allocator, llvm::Value* ptr, llvm::Value* arg_size) {
            std::string func_name = "_lfortran_realloc_alloc";
            llvm::Function *fn = LLVM::get_or_declare_function(module, func_name,
                    llvm::Type::getInt8Ty(context)->getPointerTo(), {
                        llvm::Type::getInt8Ty(context)->getPointerTo(),
                        llvm::Type::getInt8Ty(context)->getPointerTo(),
                        llvm::Type::getInt64Ty(context)
                    });
            return builder.CreateCall(fn, {
                allocator,
                builder.CreateBitCast(ptr, llvm::Type::getInt8Ty(context)->getPointerTo()),
                builder.CreateSExt(arg_size, llvm::Type::getInt64Ty(context))
            });
        }
        bool is_inline_descriptor_array(const ASR::ttype_t& asr_type) {
            ASR::ttype_t* t2 = nullptr;
            if (ASR::is_a<ASR::Pointer_t>(asr_type)) {
                t2 = ASR::down_cast<ASR::Pointer_t>(&asr_type)->m_type;
            } else if (ASR::is_a<ASR::Allocatable_t>(asr_type)) {
                t2 = ASR::down_cast<ASR::Allocatable_t>(&asr_type)->m_type;
            } else {
                return false;
            }
            if (!ASR::is_a<ASR::Array_t>(*t2)) {
                return false;
            }
            ASR::array_physical_typeType phys =
                ASR::down_cast<ASR::Array_t>(t2)->m_physical_type;
            return phys == ASR::array_physical_typeType::DescriptorArray ||
                   phys == ASR::array_physical_typeType::AssumedRankArray;
        }

        bool is_llvm_pointer(const ASR::ttype_t& asr_type) {
            /*
                True : When Pointer or Allocatable, if and only if it's not a standalone string type
                       and not an inline DescriptorArray.
            */
            return (ASR::is_a<ASR::Pointer_t>(asr_type) ||
                    ASR::is_a<ASR::Allocatable_t>(asr_type)) &&
                    !ASRUtils::is_string_only(const_cast<ASR::ttype_t*>(&asr_type)) &&
                    !is_inline_descriptor_array(asr_type);
        }

        std::string get_type_as_string(llvm::Type* type) {
            std::string type_str;
            llvm::raw_string_ostream rso(type_str);
            type->print(rso);
            return rso.str();
        }
    } // namespace LLVM

    LLVMUtils::LLVMUtils(llvm::LLVMContext& context,
        llvm::IRBuilder<>* _builder, std::string& der_type_name_,
        std::map<std::string, llvm::StructType*>& name2dertype_,
        std::map<std::string, llvm::StructType*>& name2dercontext_,
        std::vector<std::string>& struct_type_stack_,
        std::map<std::string, std::string>& dertype2parent_,
        std::map<std::string, std::map<std::string, int>>& name2memidx_,
        CompilerOptions &compiler_options_,
        std::unordered_map<std::uint64_t, std::unordered_map<std::string, llvm::Type*>>& arr_arg_type_cache_,
        std::map<std::string, std::pair<llvm::Type*, llvm::Type*>>& fname2arg_type_,
        std::map<uint64_t, llvm::Value*> &llvm_symtab_):
        context(context), builder(std::move(_builder)), str_cmp_itr(nullptr), der_type_name(der_type_name_),
        name2dertype(name2dertype_), name2dercontext(name2dercontext_),
        struct_type_stack(struct_type_stack_), dertype2parent(dertype2parent_), name2memidx(name2memidx_),
        arr_arg_type_cache(arr_arg_type_cache_), fname2arg_type(fname2arg_type_),
        dict_api_lp(nullptr), dict_api_sc(nullptr),
        set_api_lp(nullptr), set_api_sc(nullptr), compiler_options(compiler_options_), llvm_symtab(llvm_symtab_) {
            std::vector<llvm::Type*> els_4 = {
            llvm::Type::getFloatTy(context),
            llvm::Type::getFloatTy(context)};
            std::vector<llvm::Type*> els_8 = {
                llvm::Type::getDoubleTy(context),
                llvm::Type::getDoubleTy(context)};
            std::vector<llvm::Type*> els_10 = {
                getFPType(10),
                getFPType(10)};
            std::vector<llvm::Type*> els_16 = {
                llvm::Type::getFP128Ty(context),
                llvm::Type::getFP128Ty(context)};
            std::vector<llvm::Type*> els_4_ptr = {
                llvm::Type::getFloatTy(context)->getPointerTo(),
                llvm::Type::getFloatTy(context)->getPointerTo()};
            std::vector<llvm::Type*> els_8_ptr = {
                llvm::Type::getDoubleTy(context)->getPointerTo(),
                llvm::Type::getDoubleTy(context)->getPointerTo()};
            std::vector<llvm::Type*> string_descriptor_members {
                llvm::Type::getInt8Ty(context)->getPointerTo(), /* char* */
                llvm::Type::getInt64Ty(context)  /*length*/ };
            complex_type_4 = llvm::StructType::create(context, els_4, "complex_4", true);
            complex_type_8 = llvm::StructType::create(context, els_8, "complex_8", true);
            // Not packed: complex(10) and complex(16) have the alignment of
            // their parts, as in C, so they are laid out like C in a derived
            // type and their parts can be moved with aligned instructions.
            complex_type_10 = llvm::StructType::create(context, els_10, "complex_10");
            complex_type_16 = llvm::StructType::create(context, els_16, "complex_16");
            complex_type_4_ptr = llvm::StructType::create(context, els_4_ptr, "complex_4_ptr");
            complex_type_8_ptr = llvm::StructType::create(context, els_8_ptr, "complex_8_ptr");
            character_type = llvm::Type::getInt8Ty(context)->getPointerTo();
            llvm::Type *i32Ty = llvm::Type::getInt32Ty(context);
            llvm::FunctionType *fnTy = llvm::FunctionType::get(i32Ty, {}, true);
            llvm::PointerType *fnPtrTy = llvm::PointerType::get(fnTy, 0);
            llvm::PointerType *fnPtrPtrTy = llvm::PointerType::get(fnPtrTy, 0);
            vptr_type = fnPtrPtrTy;  // i32 (...)**
            // The copy function of a VTable: (source, destination, whether
            // the destination is finalized before it is defined).
            fnTy = llvm::FunctionType::get(
                llvm::Type::getVoidTy(context),
                {character_type, character_type, llvm::Type::getInt1Ty(context)}, false);
            struct_copy_functype = fnTy;  // void (i8*, i8*, i1)
            // Extended value copy function stored at vptr[-2]: (source, destination,
            // initialize_storage, use_defined_assignment, finalize_dest).
            struct_value_copy_functype = llvm::FunctionType::get(
                llvm::Type::getVoidTy(context),
                {character_type, character_type,
                 llvm::Type::getInt1Ty(context), llvm::Type::getInt1Ty(context),
                 llvm::Type::getInt1Ty(context)}, false);
            string_descriptor = llvm::StructType::create(context,string_descriptor_members, "string_descriptor");
            llvm::Type* i8Ty = llvm::Type::getInt8Ty(context);
            cfi_scalar_descriptor = llvm::StructType::create(context, {
                character_type, llvm::Type::getInt64Ty(context), i32Ty,
                i8Ty, i8Ty, i8Ty, i8Ty}, "cfi_scalar_descriptor");
        }

    llvm::Value* LLVMUtils::lfortran_free(llvm::Value* ptr) {
        std::string func_name = "_lfortran_free_alloc";
        llvm::Function *fn = LLVM::get_or_declare_function(*module, func_name,
                void_type, {
                    i8_ptr,
                    i8_ptr
                });
        const bool lazy = lazy_allocator_enabled(compiler_options);
        llvm::Value* allocator = lazy ? nullptr : get_allocator(module);
        // Null check prevents freeing null pointers and ensures dominance
        // when allocations happen conditionally but frees happen at cleanup.
        // The bitcast must be inside the non-null branch to preserve dominance.
        llvm::Value* is_null = builder->CreateIsNull(ptr);
        llvm::Function* current_fn = builder->GetInsertBlock()->getParent();
        llvm::BasicBlock* free_bb = llvm::BasicBlock::Create(context, "free_nonnull", current_fn);
        llvm::BasicBlock* cont_bb = llvm::BasicBlock::Create(context, "free_done", current_fn);
        builder->CreateCondBr(is_null, cont_bb, free_bb);
        builder->SetInsertPoint(free_bb);
        if (lazy) allocator = get_allocator(module);
        llvm::Value* ptr_i8 = builder->CreateBitCast(ptr, llvm::Type::getInt8Ty(context)->getPointerTo());
        builder->CreateCall(fn, {allocator, ptr_i8});
        builder->CreateBr(cont_bb);
        builder->SetInsertPoint(cont_bb);
        return nullptr;
    }

    llvm::Value* LLVMUtils::lfortran_free_alloc(llvm::Value* allocator, llvm::Value* ptr) {
        std::string func_name = "_lfortran_free_alloc";
        llvm::Function *fn = LLVM::get_or_declare_function(*module, func_name,
                void_type, {
                    i8_ptr,
                    i8_ptr
                });
        llvm::Value* is_null = builder->CreateIsNull(ptr);
        llvm::Function* current_fn = builder->GetInsertBlock()->getParent();
        llvm::BasicBlock* free_bb = llvm::BasicBlock::Create(context, "free_nonnull", current_fn);
        llvm::BasicBlock* cont_bb = llvm::BasicBlock::Create(context, "free_done", current_fn);
        builder->CreateCondBr(is_null, cont_bb, free_bb);
        builder->SetInsertPoint(free_bb);
        llvm::Value* ptr_i8 = builder->CreateBitCast(ptr, llvm::Type::getInt8Ty(context)->getPointerTo());
        builder->CreateCall(fn, {allocator, ptr_i8});
        builder->CreateBr(cont_bb);
        builder->SetInsertPoint(cont_bb);
        return nullptr;
    }

    llvm::Value* LLVMUtils::lfortran_free_nocheck(llvm::Value* ptr) {
        std::string func_name = "_lfortran_free_alloc";
        llvm::Function *fn = LLVM::get_or_declare_function(*module, func_name,
                void_type, {
                    i8_ptr,
                    i8_ptr
                });
        llvm::Type* const i8PtrTy = llvm::Type::getInt8Ty(context)->getPointerTo();
        llvm::Value* allocator = get_allocator(module);
        builder->CreateCall(fn, {allocator, builder->CreateBitCast(ptr, i8PtrTy)});
        return nullptr;
    }

    llvm::Value* LLVMUtils::get_allocator(llvm::Module* mod) {
        if (lazy_allocator_enabled(compiler_options)) {
            return LLVM::get_allocator(context, *mod, *builder);
        }
        // Check if the cached instance is valid for the current function.
        // Each LLVM function needs its own call to the allocator getter
        // because SSA values can't cross function boundaries.
        llvm::Function* current_fn = builder->GetInsertBlock()->getParent();
        if (allocator_instance) {
            if (auto* inst = llvm::dyn_cast<llvm::Instruction>(allocator_instance)) {
                if (inst->getFunction() == current_fn) {
                    return allocator_instance;
                }
            }
        }

        // Insert at the entry block so the value dominates all basic blocks
        llvm::BasicBlock& entry_bb = current_fn->getEntryBlock();
        llvm::IRBuilder<> entry_builder(&entry_bb, entry_bb.getFirstInsertionPt());
        allocator_instance = LLVM::get_allocator(context, *mod, entry_builder);
        return allocator_instance;
    }

    llvm::Value* LLVMUtils::string_format_fortran(const std::vector<llvm::Value*> &args, llvm::Value* decimal_mode, llvm::Value* sign_mode, llvm::Value* round_mode, bool leading_blank,
        llvm::Value* dtio_unit, llvm::Value* n_dtio, llvm::Value* dtio_procs)
    {
        llvm::Function *fn_printf = LLVM::get_or_declare_function(
            *module, "_lcompilers_string_format_fortran",
            i8_ptr,
            {i8_ptr, // allocator
            i8_ptr, i64,
            i8_ptr,
            i64->getPointerTo(),
            i32,
            i32,
            i32,
            i32,
            i32,
            i32,
            i32, // dtio_unit
            i32, // n_dtio
            i8_ptr->getPointerTo()}, true); // dtio_procs

        std::vector<llvm::Value*> full_args;
        full_args.push_back(get_allocator(module));
        // args contains 6 fixed arguments, then variadic arguments.
        for (size_t i = 0; i < 6 && i < args.size(); i++) {
            full_args.push_back(args[i]);
        }
        if (decimal_mode) {
            full_args.push_back(decimal_mode);
        } else {
            full_args.push_back(llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 0));
        }
        if (sign_mode) {
            full_args.push_back(sign_mode);
        } else {
            full_args.push_back(llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 0));
        }
        if (round_mode) {
            full_args.push_back(round_mode);
        } else {
            full_args.push_back(llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 0));
        }
        full_args.push_back(llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), leading_blank));
        full_args.push_back(dtio_unit ? dtio_unit :
            llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 0));
        full_args.push_back(n_dtio ? n_dtio :
            llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 0));
        full_args.push_back(dtio_procs ? dtio_procs : llvm::ConstantPointerNull::get(
            llvm::Type::getInt8Ty(context)->getPointerTo()->getPointerTo()));
        for (size_t i = 6; i < args.size(); i++) {
            full_args.push_back(args[i]);
        }
        auto ret = builder->CreateCall(fn_printf, full_args);
        stringFormat_return.set(ret);
        return ret;
    }
    void LLVMUtils::set_module(llvm::Module* module_) {
        module = module_;
        runtime_error_strings.clear();
        runtime_error_infos.clear();
    }

    llvm::Constant* LLVMUtils::get_runtime_error_string(const std::string &str) {
        auto it = runtime_error_strings.find(str);
        if (it != runtime_error_strings.end()) {
            return it->second;
        }
        llvm::Constant* str_ptr = LCompilers::create_global_string_ptr(
            context, *module, *builder, str);
        runtime_error_strings[str] = str_ptr;
        return str_ptr;
    }

    // Number of arguments consumed by a printf-style format string
    [[maybe_unused]] static size_t count_format_arguments(const std::string &format) {
        size_t n = 0;
        for (size_t i = 0; i < format.size(); i++) {
            if (format[i] == '%') {
                if (i + 1 < format.size() && format[i + 1] == '%') {
                    i++;
                } else {
                    n++;
                }
            }
        }
        return n;
    }

    void LLVMUtils::generate_runtime_error(llvm::Value* cond, const std::string &message,
            const std::vector<RuntimeLabel> &labels, std::string &infile,
            LocationManager& lm, const std::vector<llvm::Value*> &args) {
        llvm::Type* i8_ptr = llvm::Type::getInt8Ty(context)->getPointerTo();
        // These mirror `Span`, `lfortran_runtime_error_label` and
        // `lfortran_runtime_error_info` in lfortran_intrinsics.h
        llvm::StructType* span_type = llvm::StructType::get(context,
            {i8_ptr, i32, i32, i32, i32, i8_ptr, i32});
        llvm::StructType* label_type = llvm::StructType::get(context,
            {llvm::Type::getInt8Ty(context), i8_ptr, span_type->getPointerTo(), i32});
        llvm::StructType* info_type = llvm::StructType::get(context,
            {i8_ptr, label_type->getPointerTo(), i32});

        llvm::Function *fn = builder->GetInsertBlock()->getParent();
        llvm::BasicBlock *thenBB = llvm::BasicBlock::Create(context, "then", fn);
        llvm::BasicBlock *mergeBB = llvm::BasicBlock::Create(context, "ifcont");
        builder->CreateCondBr(cond, thenBB, mergeBB);
        builder->SetInsertPoint(thenBB);

        auto create_constant_array = [&](llvm::StructType* element_type,
                const std::vector<llvm::Constant*> &elements) -> llvm::Constant* {
            if (elements.empty()) {
                return llvm::ConstantPointerNull::get(element_type->getPointerTo());
            }
            llvm::ArrayType* array_type = llvm::ArrayType::get(element_type, elements.size());
            llvm::GlobalVariable* array = new llvm::GlobalVariable(*module, array_type,
                true, llvm::GlobalValue::PrivateLinkage,
                llvm::ConstantArray::get(array_type, elements));
            array->setUnnamedAddr(llvm::GlobalValue::UnnamedAddr::Global);
            return llvm::ConstantExpr::getBitCast(array, element_type->getPointerTo());
        };

        struct SpanLineCol {
            std::string filename;
            uint32_t start_l, start_c, last_l, last_c;
            std::string source_filename;
            uint32_t source_l;
        };
        std::vector<std::vector<SpanLineCol>> label_spans;
        // Identical runtime errors (e.g. repeated checks of one expression)
        // share their constant data
        std::string info_key = message;
        // All format arguments share one argument list, so each format
        // string must receive exactly its own arguments
        LCOMPILERS_ASSERT(count_format_arguments(message) == args.size());
        std::vector<llvm::Value*> call_args = {nullptr};
        call_args.insert(call_args.end(), args.begin(), args.end());
        for (const RuntimeLabel &label : labels) {
            LCOMPILERS_ASSERT(count_format_arguments(label.message) == label.args.size());
            label_spans.emplace_back();
            info_key += std::string(1, '\0') + (label.primary ? "1" : "0")
                + std::to_string(label.spans.size()) + std::string(1, '\0') + label.message;
            for (const diag::Span &span : label.spans) {
                // The location is reported at the logical line and file set
                // by the line directives, as diagnostics are, but the text
                // shown is that of the code that was compiled
                SpanLineCol s;
                std::string last_filename;
                const LocationManager::FileLocations *file = lm.output_pos_to_linecol(
                    span.loc.first, false, s.source_l, s.start_c, s.source_filename);
                const LocationManager::FileLocations *last_file = lm.output_pos_to_linecol(
                    span.loc.last, true, s.last_l, s.last_c, last_filename);
                const LocationManager::FileLocations::LineDirective *directive
                    = file->line_directive_at(s.source_l);
                if (last_filename != s.source_filename
                        || last_file->line_directive_at(s.last_l) != directive) {
                    s.last_l = s.source_l;
                    s.last_c = s.start_c;
                }
                if (s.source_filename.empty()) s.source_filename = infile;
                s.start_l = s.source_l;
                s.filename = s.source_filename;
                if (directive != nullptr) {
                    s.start_l = directive->logical(s.source_l);
                    s.last_l = directive->logical(s.last_l);
                    s.filename = directive->filename;
                }
                info_key += std::string(1, '\0') + s.filename + ":" + std::to_string(s.start_l)
                    + ":" + std::to_string(s.start_c) + ":" + std::to_string(s.last_l)
                    + ":" + std::to_string(s.last_c) + ":" + s.source_filename
                    + ":" + std::to_string(s.source_l);
                label_spans.back().push_back(s);
            }
            call_args.insert(call_args.end(), label.args.begin(), label.args.end());
        }

        llvm::Constant*& info = runtime_error_infos[info_key];
        if (!info) {
            std::vector<llvm::Constant*> label_values;
            for (size_t i = 0; i < labels.size(); i++) {
                std::vector<llvm::Constant*> span_values;
                for (const SpanLineCol &s : label_spans[i]) {
                    span_values.push_back(llvm::ConstantStruct::get(span_type, {
                        get_runtime_error_string(s.filename),
                        llvm::ConstantInt::get(i32, s.start_l),
                        llvm::ConstantInt::get(i32, s.start_c),
                        llvm::ConstantInt::get(i32, s.last_l),
                        llvm::ConstantInt::get(i32, s.last_c),
                        get_runtime_error_string(s.source_filename),
                        llvm::ConstantInt::get(i32, s.source_l)}));
                }
                label_values.push_back(llvm::ConstantStruct::get(label_type, {
                    llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), labels[i].primary),
                    get_runtime_error_string(labels[i].message),
                    create_constant_array(span_type, span_values),
                    llvm::ConstantInt::get(i32, span_values.size())}));
            }
            llvm::GlobalVariable* info_global = new llvm::GlobalVariable(*module, info_type,
                true, llvm::GlobalValue::PrivateLinkage,
                llvm::ConstantStruct::get(info_type, {
                    get_runtime_error_string(message),
                    create_constant_array(label_type, label_values),
                    llvm::ConstantInt::get(i32, labels.size())}));
            info_global->setUnnamedAddr(llvm::GlobalValue::UnnamedAddr::Global);
            info = llvm::ConstantExpr::getBitCast(info_global, i8_ptr);
        }
        call_args[0] = info;

        llvm::Function* error_fn = LLVM::get_or_declare_function(*module,
            "_lcompilers_runtime_error_exit", void_type, {i8_ptr}, true);
        error_fn->addFnAttr(llvm::Attribute::NoReturn);
        error_fn->addFnAttr(llvm::Attribute::NoUnwind);
        error_fn->addFnAttr(llvm::Attribute::Cold);
        builder->CreateCall(error_fn, call_args);
        builder->CreateUnreachable();
        start_new_block(mergeBB);
    }
    std::string LLVMUtils::get_llvm_type_as_string(llvm::Type* type){
        return LLVM::get_type_as_string(type);
    }
    llvm::Type* LLVMUtils::getMemberType(ASR::ttype_t* mem_type, ASR::Variable_t* member,
        llvm::Module* module) {
        llvm::Type* llvm_mem_type = nullptr;
        switch( mem_type->type ) {
            case ASR::ttypeType::Integer: {
                int a_kind = checked_integer_cast<int>(ASR::down_cast<ASR::Integer_t>(mem_type)->m_kind);
                llvm_mem_type = getIntType(a_kind);
                break;
            }
            case ASR::ttypeType::Real: {
                int a_kind = checked_integer_cast<int>(ASR::down_cast<ASR::Real_t>(mem_type)->m_kind);
                llvm_mem_type = getFPType(a_kind);
                break;
            }
            case ASR::ttypeType::StructType: {
                llvm_mem_type = getStructType(ASR::down_cast<ASR::Struct_t>(member->m_type_declaration), module);
                break;
            }
            case ASR::ttypeType::EnumType: {
                llvm_mem_type = llvm::Type::getInt32Ty(context);
                break ;
            }
            case ASR::ttypeType::UnionType: {
                llvm_mem_type = getUnion(ASR::down_cast<ASR::Union_t>(member->m_type_declaration), module);
                break;
            }
            case ASR::ttypeType::Allocatable: {
                ASR::Allocatable_t* ptr_type = ASR::down_cast<ASR::Allocatable_t>(mem_type);
                llvm_mem_type = getMemberType(ptr_type->m_type, member, module);
                if (!LLVM::is_inline_descriptor_array(*mem_type)) {
                    llvm_mem_type = llvm_mem_type->getPointerTo();
                }
                break;
            }
            case ASR::ttypeType::Pointer: {
                ASR::Pointer_t* ptr_type = ASR::down_cast<ASR::Pointer_t>(mem_type);
                llvm_mem_type = getMemberType(ptr_type->m_type, member, module);
                if (!LLVM::is_inline_descriptor_array(*mem_type)) {
                    llvm_mem_type = llvm_mem_type->getPointerTo();
                }
                break;
            }
            case ASR::ttypeType::Complex: {
                int a_kind = checked_integer_cast<int>(ASR::down_cast<ASR::Complex_t>(mem_type)->m_kind);
                llvm_mem_type = getComplexType(a_kind);
                break;
            }
            case ASR::ttypeType::String: {
                llvm_mem_type = character_type;
                break;
            }
            case ASR::ttypeType::CPtr: {
                llvm_mem_type = llvm::Type::getVoidTy(context)->getPointerTo();
                break;
            }
            default:
                throw CodeGenError("Cannot identify the type of member, '" +
                                    std::string(member->m_name) +
                                    "' in derived type, '" + der_type_name + "'.",
                                    member->base.base.loc);
        }
        return llvm_mem_type;
    }

    void LLVMUtils::createStructTypeContext(ASR::Struct_t* der_type) {
        std::string der_type_name = get_type_key(der_type);
        if (name2dercontext.find(der_type_name) == name2dercontext.end() ) {
            llvm::StructType* der_type_llvm = llvm::StructType::create(context,
                                {},
                                der_type_name,
                                der_type->m_is_packed);
            name2dercontext[der_type_name] = der_type_llvm;
            if( der_type->m_parent != nullptr ) {
                ASR::Struct_t *par_der_type = ASR::down_cast<ASR::Struct_t>(
                                                ASRUtils::symbol_get_past_external(der_type->m_parent));
                createStructTypeContext(par_der_type);
            }
            for( size_t i = 0; i < der_type->n_members; i++ ) {
                std::string member_name = der_type->m_members[i];
                ASR::symbol_t* sym = der_type->m_symtab->get_symbol(member_name);
                if (ASR::is_a<ASR::Struct_t>(*sym)) {
                    ASR::Struct_t *d_type = ASR::down_cast<ASR::Struct_t>(sym);
                    createStructTypeContext(d_type);
                }
            }
        }
    }

    llvm::Type* LLVMUtils::getStructType(ASR::Struct_t* der_type, llvm::Module* module, bool is_pointer) {
        std::string der_type_name = get_type_key(der_type);
        createStructTypeContext(der_type);
        if (std::find(struct_type_stack.begin(), struct_type_stack.end(),
                        der_type_name) != struct_type_stack.end()) {
            LCOMPILERS_ASSERT(name2dercontext.find(der_type_name) != name2dercontext.end());
            if (is_pointer) {
                return name2dercontext[der_type_name]->getPointerTo();
            }
            return name2dercontext[der_type_name];
        }
        struct_type_stack.push_back(der_type_name);
        llvm::StructType** der_type_llvm;
        if (name2dertype.find(der_type_name) != name2dertype.end() ) {
            der_type_llvm = &name2dertype[der_type_name];
        } else {
            der_type_llvm = &name2dercontext[der_type_name];
            std::vector<llvm::Type*> member_types;
            int member_idx = 0;
            if( der_type->m_parent != nullptr ) {
                ASR::Struct_t *par_der_type = ASR::down_cast<ASR::Struct_t>(
                                                        ASRUtils::symbol_get_past_external(der_type->m_parent));
                llvm::Type* par_llvm = getStructType(par_der_type, module);
                member_types.push_back(par_llvm);
                dertype2parent[der_type_name] = get_type_key(par_der_type);
                member_idx += 1;
            }
            Allocator al(1024);
            for( size_t i = 0; i < der_type->n_members; i++ ) {
                std::string member_name = der_type->m_members[i];
                ASR::Variable_t* member = ASR::down_cast<ASR::Variable_t>(der_type->m_symtab->get_symbol(member_name));
                llvm::Type* llvm_mem_type;
                // bind(C)/SEQUENCE: non-pointer, non-allocatable character maps
                // to an inline [count*len*kind x i8] byte blob
                ASR::ttype_t* mem_type = member->m_type;
                if (ASRUtils::is_inline_character_struct_member(
                        der_type, mem_type)) {
                    int64_t inline_bytes =
                        ASRUtils::inline_character_storage_size(mem_type);
                    llvm_mem_type = llvm::ArrayType::get(
                        llvm::Type::getInt8Ty(context), (uint64_t)inline_bytes);
                } else {
                    llvm_mem_type = get_type_from_ttype_t_util(ASRUtils::EXPR(ASR::make_Var_t(
                        al, member->base.base.loc, &member->base)), member->m_type, module, member->m_abi);
                }
                member_types.push_back(llvm_mem_type);
                name2memidx[der_type_name][std::string(member->m_name)] = member_idx;
                member_idx++;
            }
            // Don't pack structs in new_classes mode (they contain or inherit vtable pointers)
            bool should_pack = der_type->m_is_packed;
            (*der_type_llvm)->setBody(member_types, should_pack);
            name2dertype[der_type_name] = *der_type_llvm;
        }
        struct_type_stack.pop_back();
        if ( is_pointer ) {
            return (*der_type_llvm)->getPointerTo();
        }
        return (llvm::Type*) *der_type_llvm;
    }

    llvm::Type* LLVMUtils::getUnion(ASR::Union_t* union_type,
        llvm::Module* module, bool is_pointer) {
        std::string union_type_name = get_type_key(&union_type->base);
        llvm::StructType* union_type_llvm = nullptr;
        if( name2dertype.find(union_type_name) != name2dertype.end() ) {
            union_type_llvm = name2dertype[union_type_name];
        } else {
            const std::map<std::string, ASR::symbol_t*>& scope = union_type->m_symtab->get_scope();
            llvm::DataLayout data_layout(module->getDataLayout());
            llvm::Type* max_sized_type = nullptr;
            size_t max_type_size = 0;
            for( auto itr = scope.begin(); itr != scope.end(); itr++ ) {
                ASR::Variable_t* member = ASR::down_cast<ASR::Variable_t>(ASRUtils::symbol_get_past_external(itr->second));
                llvm::Type* llvm_mem_type = getMemberType(member->m_type, member, module);
                size_t type_size = data_layout.getTypeAllocSize(llvm_mem_type);
                if( max_type_size < type_size ) {
                    max_sized_type = llvm_mem_type;
                    type_size = max_type_size;
                }
            }
            union_type_llvm = llvm::StructType::create(context, {max_sized_type}, union_type_name);
            name2dertype[union_type_name] = union_type_llvm;
        }
        if( is_pointer ) {
            return union_type_llvm->getPointerTo();
        }
        return (llvm::Type*) union_type_llvm;
    }

    llvm::Type* LLVMUtils::getClassType(ASR::Struct_t* der_type, bool is_pointer) {
        bool is_upoly = ASRUtils::is_unlimited_polymorphic_type(der_type);
        std::string der_type_name = get_type_key(der_type);
        if (!is_upoly) {
            der_type_name += "_class";
        }
        llvm::StructType* der_type_llvm = nullptr;
        if( name2dertype.find(der_type_name) != name2dertype.end() ) {
            der_type_llvm = name2dertype[der_type_name];
        } else {
            // Forward-declare the class type as opaque and register it
            // in the cache to prevent new struct type creation in case of recursive types.
            der_type_llvm = llvm::StructType::create(context, der_type_name);
            name2dertype[der_type_name] = der_type_llvm;
            llvm::Type* inner_type = nullptr;
            if (is_upoly) {
                // %_unlimited_polymorphic_type = <(i32,..)**, i8*>
                inner_type = i8_ptr;
            } else {
                // %_class = <(i32,..)**, %_struct>
                inner_type = getStructType(der_type, module, true);
            }
            der_type_llvm->setBody({ vptr_type, inner_type }, true);
        }
        LCOMPILERS_ASSERT(der_type_llvm != nullptr);
        if( is_pointer ) {
            return der_type_llvm->getPointerTo();
        }
        return (llvm::Type*) der_type_llvm;
    }

    llvm::Type* LLVMUtils::getFPType(int a_kind, bool get_pointer) {
        llvm::Type* type_ptr = nullptr;
        if( get_pointer ) {
            switch(a_kind)
            {
                case 4:
                    type_ptr = llvm::Type::getFloatTy(context)->getPointerTo();
                    break;
                case 8:
                    type_ptr =  llvm::Type::getDoubleTy(context)->getPointerTo();
                    break;
                case 10:
#if defined(__APPLE__) && defined(__aarch64__)
                    // Apple arm64: kind 10 is stored as fp128 (the C long
                    // double is a double)
                    type_ptr = llvm::Type::getFP128Ty(context)->getPointerTo();
#elif defined(__APPLE__)
                    // macOS x86-64: kind 10 is stored as double (the C long
                    // double is the x87 80-bit type)
                    type_ptr = llvm::Type::getDoubleTy(context)->getPointerTo();
#else
                    // Linux/Windows x86: 80-bit extended precision
                    type_ptr = llvm::Type::getX86_FP80Ty(context)->getPointerTo();
#endif
                    break;
                case 16:
                    type_ptr = llvm::Type::getFP128Ty(context)->getPointerTo();
                    break;
                default:
                    throw CodeGenError("Only 32, 64, 80 and 128 bits real kinds are supported.");
            }
        } else {
            switch(a_kind)
            {
                case 4:
                    type_ptr = llvm::Type::getFloatTy(context);
                    break;
                case 8:
                    type_ptr = llvm::Type::getDoubleTy(context);
                    break;
                case 10:
#if defined(__APPLE__) && defined(__aarch64__)
                    // Apple arm64: kind 10 is stored as fp128 (the C long
                    // double is a double)
                    type_ptr = llvm::Type::getFP128Ty(context);
#elif defined(__APPLE__)
                    // macOS x86-64: kind 10 is stored as double (the C long
                    // double is the x87 80-bit type)
                    type_ptr = llvm::Type::getDoubleTy(context);
#else
                    // Linux/Windows x86: 80-bit extended precision
                    type_ptr = llvm::Type::getX86_FP80Ty(context);
#endif
                    break;
                case 16:
                    type_ptr = llvm::Type::getFP128Ty(context);
                    break;
                default:
                    throw CodeGenError("Only 32, 64, 80 and 128bits real kinds are supported.");
            }
        }
        return type_ptr;
    }

    llvm::Type* LLVMUtils::getComplexType(int a_kind, bool get_pointer) {
        llvm::Type* type = nullptr;
        switch(a_kind)
        {
            case 4:
                type = complex_type_4;
                break;
            case 8:
                type = complex_type_8;
                break;
            case 10:
                type = complex_type_10;
                break;
            case 16:
                type = complex_type_16;
                break;
            default:
                throw CodeGenError("Only 32, 64, 80 and 128 bits complex kinds are supported.");
        }
        if( type != nullptr ) {
            if( get_pointer ) {
                return type->getPointerTo();
            } else {
                return type;
            }
        }
        return nullptr;
    }

    llvm::Type* LLVMUtils::get_StringType(ASR::ttype_t* type){
        ASR::String_t* str = ASR::down_cast<ASR::String_t>(ASRUtils::extract_type(type));
        switch (str->m_physical_type)
        {
        case ASR::DescriptorString:
            return string_descriptor;
        case ASR::CChar:
            return llvm::Type::getInt8Ty(context);
        default:
            throw LCompilersException("Unhandled string physical type");
            break;
        }
    }

    llvm::Type* LLVMUtils::get_el_type(ASR::expr_t* expr, ASR::ttype_t* m_type_, llvm::Module* module,
            ASR::symbol_t* type_declaration) {
        int a_kind = ASRUtils::extract_kind_from_ttype_t(m_type_);
        llvm::Type* el_type = nullptr;
        bool is_pointer = LLVM::is_llvm_pointer(*m_type_);
        ASR::ttype_t* m_type = ASRUtils::type_get_past_allocatable_pointer(m_type_);
        switch(m_type->type) {
            case ASR::ttypeType::Integer: {
                el_type = getIntType(a_kind, is_pointer);
                break;
            }
            case ASR::ttypeType::UnsignedInteger: {
                el_type = getIntType(a_kind, is_pointer);
                break;
            }
            case ASR::ttypeType::Real: {
                el_type = getFPType(a_kind, is_pointer);
                break;
            }
            case ASR::ttypeType::Complex: {
                el_type = getComplexType(a_kind, is_pointer);
                break;
            }
            case ASR::ttypeType::Logical: {
                el_type = getIntType(a_kind, is_pointer);
                break;
            }
            case ASR::ttypeType::CPtr: {
                el_type = llvm::Type::getVoidTy(context)->getPointerTo();
                break;
            }
            case ASR::ttypeType::StructType: {
                if (expr || type_declaration) {
                    ASR::symbol_t* struct_sym = ASRUtils::symbol_get_past_external(expr
                        ? ASRUtils::get_struct_sym_from_struct_expr(expr) : type_declaration);
                    if (ASR::down_cast<ASR::StructType_t>(m_type)->m_is_cstruct) {
                        el_type = getStructType(ASR::down_cast<ASR::Struct_t>(struct_sym),
                                                module);
                    } else {
                        el_type = getClassType(ASR::down_cast<ASR::Struct_t>(struct_sym));
                    }
                } else {
                    // Without an expression or a declaration there is no
                    // Struct symbol to lay the type out from, so it is laid
                    // out as an anonymous struct of its member types. A
                    // member is laid out the way it would be anywhere else
                    // -- an allocatable one as its descriptor -- which is
                    // more than an element type can be.
                    ASR::StructType_t* st = ASR::down_cast<ASR::StructType_t>(m_type);
                    std::vector<llvm::Type*> member_types;
                    for (size_t i = 0; i < st->n_data_member_types; i++) {
                        member_types.push_back(get_type_from_ttype_t_util(
                            st->m_data_member_types[i], nullptr, module));
                    }
                    el_type = llvm::StructType::get(context, member_types);
                }
                break;
            }
            case ASR::ttypeType::UnionType: {
                el_type = getUnion(ASR::down_cast<ASR::Union_t>(
                                                ASRUtils::symbol_get_past_external(expr
                                                    ? ASRUtils::get_union_sym_from_union_expr(expr) : type_declaration)),
                                            module);
                break;
            }
            case ASR::ttypeType::String: {
                el_type = get_StringType(m_type_);
                break;
            }
            default:
                LCOMPILERS_ASSERT(false);
                break;
        }
        return el_type;
    }

    int32_t get_type_size(ASR::ttype_t* asr_type, llvm::Type* llvm_type,
                          int32_t a_kind, llvm::Module* module) {
        if( LLVM::is_llvm_struct(asr_type) ||
            ASR::is_a<ASR::String_t>(*asr_type) ||
            ASRUtils::is_allocatable_descriptor_string(asr_type) ||
            ASR::is_a<ASR::Complex_t>(*asr_type) ) {
            llvm::DataLayout data_layout(module->getDataLayout());
            return static_cast<int32_t>(data_layout.getTypeAllocSize(llvm_type));
        }
        return a_kind;
    }

    llvm::Type* LLVMUtils::get_dict_type(ASR::expr_t* dict_expr, ASR::ttype_t* asr_type, llvm::Module* module,
            ASR::symbol_t* type_declaration) {
        ASR::Dict_t* asr_dict = ASR::down_cast<ASR::Dict_t>(asr_type);
        bool is_local_array_type = false, is_local_malloc_array_type = false;
        bool is_local_list = false;
        ASR::dimension_t* local_m_dims = nullptr;
        int local_n_dims = 0;
        int local_a_kind = -1;
        ASR::storage_typeType local_m_storage = ASR::storage_typeType::Default;
        llvm::Type* key_llvm_type = get_type_from_ttype_t(dict_expr, asr_dict->m_key_type, type_declaration, local_m_storage,
                                                            is_local_array_type, is_local_malloc_array_type,
                                                            is_local_list, local_m_dims, local_n_dims,
                                                            local_a_kind, module);
        int32_t key_type_size = get_type_size(asr_dict->m_key_type, key_llvm_type, local_a_kind, module);
        llvm::Type* value_llvm_type = get_type_from_ttype_t(dict_expr, asr_dict->m_value_type, type_declaration, local_m_storage,
                                                            is_local_array_type, is_local_malloc_array_type,
                                                            is_local_list, local_m_dims, local_n_dims,
                                                            local_a_kind, module);
        int32_t value_type_size = get_type_size(asr_dict->m_value_type, value_llvm_type, local_a_kind, module);
        std::string key_type_code = ASRUtils::get_type_code(asr_dict->m_key_type);
        std::string value_type_code = ASRUtils::get_type_code(asr_dict->m_value_type);
        set_dict_api(asr_dict);
        return dict_api->get_dict_type(key_type_code, value_type_code, key_type_size,
                                        value_type_size, key_llvm_type, value_llvm_type);
    }

    llvm::Type* LLVMUtils::get_list_type(llvm::Type* el_llvm_type, ASR::ttype_t* el_type,
            int32_t a_kind, llvm::Module* module) {
        std::string el_type_code = ASRUtils::get_type_code(el_type);
        return list_api->get_list_type(el_llvm_type, el_type_code,
            get_type_size(el_type, el_llvm_type, a_kind, module));
    }

    llvm::Type* LLVMUtils::get_list_type(ASR::ttype_t* el_type, llvm::Module* module) {
        bool is_local_array_type = false, is_local_malloc_array_type = false;
        bool is_local_list = false;
        ASR::dimension_t* local_m_dims = nullptr;
        int local_n_dims = 0;
        int local_a_kind = -1;
        ASR::storage_typeType local_m_storage = ASR::storage_typeType::Default;
        llvm::Type* el_llvm_type = get_type_from_ttype_t(nullptr, el_type, nullptr, local_m_storage,
                                                         is_local_array_type, is_local_malloc_array_type,
                                                         is_local_list, local_m_dims, local_n_dims,
                                                         local_a_kind, module);
        return get_list_type(el_llvm_type, el_type, local_a_kind, module);
    }

    llvm::Type* LLVMUtils::get_set_type(ASR::expr_t* set_expr, ASR::ttype_t* asr_type, llvm::Module* module,
            ASR::symbol_t* type_declaration) {
        ASR::Set_t* asr_set = ASR::down_cast<ASR::Set_t>(asr_type);
        bool is_local_array_type = false, is_local_malloc_array_type = false;
        bool is_local_list = false;
        ASR::dimension_t* local_m_dims = nullptr;
        int local_n_dims = 0;
        int local_a_kind = -1;
        ASR::storage_typeType local_m_storage = ASR::storage_typeType::Default;
        llvm::Type* el_llvm_type = get_type_from_ttype_t(set_expr, asr_set->m_type, type_declaration, local_m_storage,
                                                            is_local_array_type, is_local_malloc_array_type,
                                                            is_local_list, local_m_dims, local_n_dims,
                                                            local_a_kind, module);
        int32_t el_type_size = get_type_size(asr_set->m_type, el_llvm_type, local_a_kind, module);
        std::string el_type_code = ASRUtils::get_type_code(asr_set->m_type);
        set_set_api(asr_set);
        return set_api->get_set_type(el_type_code, el_type_size,
                                                 el_llvm_type);
    }

    llvm::Type* LLVMUtils::get_arg_type_from_ttype_t(ASR::expr_t* arg_expr, ASR::ttype_t* asr_type,
        ASR::symbol_t *type_declaration, ASR::abiType m_abi, ASR::abiType arg_m_abi,
        ASR::storage_typeType m_storage, bool arg_m_value_attr, int& n_dims,
        int& a_kind, bool& is_array_type, ASR::intentType arg_intent, llvm::Module* module,
        bool get_pointer) {
        llvm::Type* type = nullptr;

        #define handle_llvm_pointers2() bool is_pointer_ = ASRUtils::is_class_type(t2) || \
            (ASR::is_a<ASR::String_t>(*t2) && arg_m_abi != ASR::abiType::BindC) || \
            (ASR::is_a<ASR::Array_t>(*t2) && \
             (ASR::down_cast<ASR::Array_t>(t2)->m_physical_type == ASR::array_physical_typeType::DescriptorArray || \
              ASR::down_cast<ASR::Array_t>(t2)->m_physical_type == ASR::array_physical_typeType::AssumedRankArray)); \
            type = get_arg_type_from_ttype_t(arg_expr, t2, type_declaration, m_abi, arg_m_abi, \
                        m_storage, arg_m_value_attr, n_dims, a_kind, \
                        is_array_type, arg_intent, module, get_pointer); \
            if( !is_pointer_ ) { \
                type = type->getPointerTo(); \
            } \

        #define handle_llvm_pointers_new_classes() bool is_pointer_ = (ASR::is_a<ASR::String_t>(*t2) && arg_m_abi != ASR::abiType::BindC) || \
            (ASR::is_a<ASR::Array_t>(*t2) && \
             (ASR::down_cast<ASR::Array_t>(t2)->m_physical_type == ASR::array_physical_typeType::DescriptorArray || \
              ASR::down_cast<ASR::Array_t>(t2)->m_physical_type == ASR::array_physical_typeType::AssumedRankArray)); \
            type = get_arg_type_from_ttype_t(arg_expr, t2, type_declaration, m_abi, arg_m_abi, \
                        m_storage, arg_m_value_attr, n_dims, a_kind, \
                        is_array_type, arg_intent, module, get_pointer); \
            if( !is_pointer_ ) { \
                type = type->getPointerTo(); \
            } \
            /* A CPtr by itself is passed as the void*, not as a reference */ \
            if( ASR::is_a<ASR::CPtr_t>(*t2) ) { \
                type = type->getPointerTo(); \
            } \


        switch (asr_type->type) {
            case ASR::ttypeType::Array: {
                ASR::Array_t* v_type = ASR::down_cast<ASR::Array_t>(asr_type);
                switch( v_type->m_physical_type ) {
                    case ASR::array_physical_typeType::DescriptorArray: {
                        is_array_type = true;
                        llvm::Type* el_type = get_el_type(arg_expr, v_type->m_type, module);
                        type = arr_api->get_array_type(arg_expr, asr_type, el_type, get_pointer);
                        break;
                    }
                    case ASR::array_physical_typeType::PointerArray: {
                        type = nullptr;
                        if( ASR::is_a<ASR::Complex_t>(*v_type->m_type) ) {
                            ASR::Complex_t* complex_t = ASR::down_cast<ASR::Complex_t>(v_type->m_type);
                            type = getComplexType(checked_integer_cast<int>(complex_t->m_kind), true);
                        }


                        if( type == nullptr ) {
                            // Use the array element storage type for data pointers.
                            // In particular, logical arrays are byte-backed (i8) in memory.
                            type = get_el_type(arg_expr, v_type->m_type, module)->getPointerTo();
                        }
                        break;
                    }
                    case ASR::array_physical_typeType::UnboundedPointerArray: {
                        type = nullptr;
                        if( ASR::is_a<ASR::Complex_t>(*v_type->m_type) ) {
                            ASR::Complex_t* complex_t = ASR::down_cast<ASR::Complex_t>(v_type->m_type);
                            type = getComplexType(checked_integer_cast<int>(complex_t->m_kind), true);
                        }


                        if( type == nullptr ) {
                            // Use the array element storage type for data pointers.
                            // In particular, logical arrays are byte-backed (i8) in memory.
                            type = get_el_type(arg_expr, v_type->m_type, module)->getPointerTo();
                        }
                        break;
                    }
                    case ASR::array_physical_typeType::FixedSizeArray: {
                        type = llvm::ArrayType::get(get_el_type(arg_expr, v_type->m_type, module),
                                        ASRUtils::get_fixed_size_of_array(
                                            v_type->m_dims, v_type->n_dims))->getPointerTo();
                        break;
                    }
                    case ASR::array_physical_typeType::StringArraySinglePointer: {
                        // The ASR physical type specifies a flat C character
                        // buffer, independent of its rank or extents.
                        type = character_type;
                        break;
                    }
                    case ASR::array_physical_typeType::AssumedRankArray: {
                        is_array_type = true;
                        llvm::Type* el_type = get_el_type(arg_expr, v_type->m_type, module);
                        type = arr_api->get_array_type(arg_expr, asr_type, el_type, get_pointer);
                        break;
                    }
                    default: {
                        LCOMPILERS_ASSERT(false);
                    }
                }
                break;
            }
            case (ASR::ttypeType::Integer) : {
                ASR::Integer_t* v_type = ASR::down_cast<ASR::Integer_t>(asr_type);
                a_kind = checked_integer_cast<int>(v_type->m_kind);
                if (arg_m_abi == ASR::abiType::BindC
                    && arg_m_value_attr) {
                    type = getIntType(a_kind, false);
                } else {
                    type = getIntType(a_kind, true);
                }
                break;
            }
            case (ASR::ttypeType::UnsignedInteger) : {
                ASR::UnsignedInteger_t* v_type = ASR::down_cast<ASR::UnsignedInteger_t>(asr_type);
                a_kind = checked_integer_cast<int>(v_type->m_kind);
                if (arg_m_abi == ASR::abiType::BindC
                    && arg_m_value_attr) {
                    type = getIntType(a_kind, false);
                } else {
                    type = getIntType(a_kind, true);
                }
                break;
            }
            case (ASR::ttypeType::Pointer) : {
                ASR::ttype_t *t2 = ASRUtils::type_get_past_pointer(asr_type);
                if (ASR::is_a<ASR::FunctionType_t>(*t2)) {
                    // Pointer(FunctionType) returns the same LLVM type as FunctionType (fntype*)
                    // The extra indirection for by-reference passing is handled in convert_args
                    type = get_arg_type_from_ttype_t(arg_expr, t2, type_declaration, m_abi, arg_m_abi,
                                m_storage, arg_m_value_attr, n_dims, a_kind,
                                is_array_type, arg_intent, module, get_pointer);
                } else {
                    handle_llvm_pointers_new_classes()
                }
                break;
            }
            case (ASR::ttypeType::Allocatable) : {
                ASR::ttype_t *t2 = ASRUtils::type_get_past_allocatable(asr_type);
                handle_llvm_pointers_new_classes()
                break;
            }
            case (ASR::ttypeType::Real) : {
                ASR::Real_t* v_type = ASR::down_cast<ASR::Real_t>(asr_type);
                a_kind = checked_integer_cast<int>(v_type->m_kind);
                if (arg_m_abi == ASR::abiType::BindC
                    && arg_m_value_attr) {
                    type = getFPType(a_kind, false);
                } else {
                    type = getFPType(a_kind, true);
                }
                break;
            }
            case (ASR::ttypeType::Complex) : {
                ASR::Complex_t* v_type = ASR::down_cast<ASR::Complex_t>(asr_type);
                a_kind = checked_integer_cast<int>(v_type->m_kind);
                if (m_abi != ASR::abiType::BindC
                    || startswith(compiler_options.target, "wasm")) {
                    type = getComplexType(a_kind, true);
                } else {
                    if (arg_m_abi == ASR::abiType::BindC
                            && arg_m_value_attr) {
                        if (a_kind == 4) {
                            type = get_c_complex4_arg_type();
                        } else {
                            LCOMPILERS_ASSERT(a_kind == 8 || a_kind == 10 || a_kind == 16)
                            if (compiler_options.platform == Platform::Windows) {
                                // 128 bit aggregate type is passed by reference
                                type = getComplexType(a_kind, true);
                            } else {
                                // Pass by value
                                type = getComplexType(a_kind, false);
                            }
                        }
                    } else {
                        type = getComplexType(a_kind, true);
                    }
                }
                break;
            }
            case (ASR::ttypeType::String) : {
                a_kind = checked_integer_cast<int>(ASR::down_cast<ASR::String_t>(asr_type)->m_kind);
                if (arg_m_abi == ASR::abiType::BindC
                    && arg_m_value_attr) {
                    type = get_StringType(asr_type);
                } else {
                    type = get_StringType(asr_type)->getPointerTo();
                }
                break;
            }
            case (ASR::ttypeType::Logical) : {
                ASR::Logical_t* v_type = ASR::down_cast<ASR::Logical_t>(asr_type);
                a_kind = checked_integer_cast<int>(v_type->m_kind);
                if (arg_m_abi == ASR::abiType::BindC
                    && arg_m_value_attr) {
                    type = getIntType(a_kind);
                } else {
                    type = getIntType(a_kind)->getPointerTo();
                }
                break;
            }
            case (ASR::ttypeType::StructType) : {
                if (type_declaration) {
                    type_declaration = ASRUtils::symbol_get_past_external(type_declaration);
                    if (ASR::down_cast<ASR::StructType_t>(asr_type)->m_is_cstruct) {
                        type = getStructType(
                            ASR::down_cast<ASR::Struct_t>(type_declaration), module, true);
                    } else {
                        type = getClassType(ASR::down_cast<ASR::Struct_t>(type_declaration), true);
                    }
                } else {
                    if (ASR::down_cast<ASR::StructType_t>(asr_type)->m_is_cstruct) {
                        type = getStructType(
                            ASR::down_cast<ASR::Struct_t>(
                                ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(arg_expr))),
                            module,
                            true);
                    } else {
                        type
                            = getClassType(ASR::down_cast<ASR::Struct_t>(
                                               ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(arg_expr))),
                                           true);
                    }
                }
                break;
            }
            case (ASR::ttypeType::CPtr) : {
                type = llvm::Type::getVoidTy(context)->getPointerTo();
                break;
            }
            case (ASR::ttypeType::Tuple) : {
                type = get_type_from_ttype_t_util(arg_expr, asr_type, module)->getPointerTo();
                break;
            }
            case (ASR::ttypeType::List) : {
                bool is_array_type = false, is_malloc_array_type = false;
                bool is_list = true;
                ASR::dimension_t *m_dims = nullptr;
                ASR::List_t* asr_list = ASR::down_cast<ASR::List_t>(asr_type);
                llvm::Type* el_llvm_type = get_type_from_ttype_t(arg_expr, asr_list->m_type, nullptr, m_storage,
                                                                 is_array_type,
                                                                 is_malloc_array_type,
                                                                 is_list, m_dims, n_dims,
                                                                 a_kind, module, m_abi);
                int32_t type_size = -1;
                if( LLVM::is_llvm_struct(asr_list->m_type) ||
                    ASR::is_a<ASR::String_t>(*asr_list->m_type) ||
                    ASRUtils::is_allocatable_descriptor_string(asr_list->m_type) ||
                    ASR::is_a<ASR::Complex_t>(*asr_list->m_type) ) {
                    llvm::DataLayout data_layout(module->getDataLayout());
                    type_size = static_cast<int32_t>(data_layout.getTypeAllocSize(el_llvm_type));
                } else {
                    type_size = a_kind;
                }
                std::string el_type_code = ASRUtils::get_type_code(asr_list->m_type);
                type = list_api->get_list_type(el_llvm_type, el_type_code, type_size)->getPointerTo();
                break;
            }
            case ASR::ttypeType::EnumType: {
                if (arg_m_abi == ASR::abiType::BindC
                    && arg_m_value_attr) {
                    type = llvm::Type::getInt32Ty(context);
                } else {
                    type = llvm::Type::getInt32Ty(context)->getPointerTo();
                }
                break ;
            }
            case (ASR::ttypeType::Dict): {
                ASR::Dict_t* asr_dict = ASR::down_cast<ASR::Dict_t>(asr_type);
                std::string key_type_code = ASRUtils::get_type_code(asr_dict->m_key_type);
                std::string value_type_code = ASRUtils::get_type_code(asr_dict->m_value_type);

                bool is_array_type = false, is_malloc_array_type = false;
                bool is_list = false;
                ASR::dimension_t* m_dims = nullptr;
                llvm::Type* key_llvm_type = get_type_from_ttype_t(arg_expr, asr_dict->m_key_type, type_declaration, m_storage,
                                                                  is_array_type,
                                                                  is_malloc_array_type,
                                                                  is_list, m_dims, n_dims,
                                                                  a_kind, module, m_abi);
                llvm::Type* value_llvm_type = get_type_from_ttype_t(arg_expr, asr_dict->m_value_type, type_declaration, m_storage,
                                                                    is_array_type,
                                                                    is_malloc_array_type,
                                                                    is_list, m_dims, n_dims,
                                                                    a_kind, module, m_abi);
                int32_t key_type_size = get_type_size(asr_dict->m_key_type, key_llvm_type, a_kind, module);
                int32_t value_type_size = get_type_size(asr_dict->m_value_type, value_llvm_type, a_kind, module);
                set_dict_api(asr_dict);
                type = dict_api->get_dict_type(key_type_code, value_type_code,
                                                key_type_size, value_type_size,
                                                key_llvm_type, value_llvm_type)->getPointerTo();
                break;
            }
            case (ASR::ttypeType::Set): {
                ASR::Set_t* asr_set = ASR::down_cast<ASR::Set_t>(asr_type);
                std::string el_type_code = ASRUtils::get_type_code(asr_set->m_type);

                bool is_array_type = false, is_malloc_array_type = false;
                bool is_list = false;
                ASR::dimension_t* m_dims = nullptr;
                llvm::Type* el_llvm_type = get_type_from_ttype_t(arg_expr, asr_set->m_type, type_declaration, m_storage,
                                                                  is_array_type,
                                                                  is_malloc_array_type,
                                                                  is_list, m_dims, n_dims,
                                                                  a_kind, module, m_abi);
                int32_t el_type_size = get_type_size(asr_set->m_type, el_llvm_type, a_kind, module);
                set_set_api(asr_set);
                type = set_api->get_set_type(el_type_code, el_type_size, el_llvm_type)->getPointerTo();
                break;
            }
            case ASR::ttypeType::FunctionType: {
                if (type_declaration != nullptr) {
                    ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(
                        ASRUtils::symbol_get_past_external(type_declaration));
                    type = get_function_type(*fn, module)->getPointerTo();
                } else if (ASRUtils::is_opaque_procedure_type(asr_type)) {
                    type = get_opaque_procedure_ptr_type(
                        *ASR::down_cast<ASR::FunctionType_t>(asr_type), module);
                } else {
                    // No type declaration available (e.g., procedure parameter
                    // of implicit interface). Create function type directly
                    // from FunctionType information.
                    ASR::FunctionType_t* ft = ASR::down_cast<ASR::FunctionType_t>(asr_type);
                    llvm::Type* return_type;
                    if (ft->m_return_var_type != nullptr) {
                        return_type = get_type_from_ttype_t_util(nullptr, ft->m_return_var_type, module);
                    } else {
                        return_type = llvm::Type::getVoidTy(context);
                    }
                    std::vector<llvm::Type*> arg_types;
                    for (size_t i = 0; i < ft->n_arg_types; i++) {
                        llvm::Type* arg_t = get_type_from_ttype_t_util(nullptr, ft->m_arg_types[i], module);
                        // Function arguments are passed as pointers
                        arg_types.push_back(arg_t->getPointerTo());
                    }
                    llvm::FunctionType* fn_type = llvm::FunctionType::get(return_type, arg_types, false);
                    type = fn_type->getPointerTo();
                }
                break ;
            }
            default :
                LCOMPILERS_ASSERT(false);
        }
        return type;
    }

    void LLVMUtils::set_dict_api(ASR::Dict_t* dict_type) {
        if( ASRUtils::is_allocatable_descriptor_string(dict_type->m_key_type) ) {
            dict_api = dict_api_sc;
        } else {
            dict_api = dict_api_lp;
        }
    }

    llvm::Type* LLVMUtils::get_dict_sc_kvp_type(ASR::ttype_t* key_type, ASR::ttype_t* value_type) {
        return static_cast<LLVMDictSeparateChaining*>(dict_api_sc)
            ->get_key_value_pair_type(key_type, value_type);
    }

    void LLVMUtils::set_set_api(ASR::Set_t* /*set_type*/) {
        // As per benchmarks, separate chaining
        // does not provide significant gains over
        // linear probing.
        set_api = set_api_lp;
    }

    namespace {
        // The scalars that an LLVM type is made of, with their byte offsets
        void flatten_scalar_fields(llvm::Type* t, uint64_t offset,
                const llvm::DataLayout& dl,
                std::vector<std::pair<uint64_t, llvm::Type*>>& fields) {
            if (llvm::StructType* st = llvm::dyn_cast<llvm::StructType>(t)) {
                const llvm::StructLayout* layout = dl.getStructLayout(st);
                for (unsigned i = 0; i < st->getNumElements(); i++) {
                    flatten_scalar_fields(st->getElementType(i),
                        offset + layout->getElementOffset(i), dl, fields);
                }
            } else if (llvm::ArrayType* at = llvm::dyn_cast<llvm::ArrayType>(t)) {
                uint64_t el_size = dl.getTypeAllocSize(at->getElementType());
                for (uint64_t i = 0; i < at->getNumElements(); i++) {
                    flatten_scalar_fields(at->getElementType(),
                        offset + i * el_size, dl, fields);
                }
            } else {
                fields.push_back({offset, t});
            }
        }

        // Takes the x86-64 System V registers that LLVM passes an argument
        // of type `t` in: an aggregate is passed as its elements.
        void count_sysv_arg_registers(llvm::Type* t, int& free_int_regs,
                int& free_sse_regs) {
            if (llvm::StructType* st = llvm::dyn_cast<llvm::StructType>(t)) {
                for (unsigned i = 0; i < st->getNumElements(); i++) {
                    count_sysv_arg_registers(st->getElementType(i),
                        free_int_regs, free_sse_regs);
                }
            } else if (llvm::ArrayType* at = llvm::dyn_cast<llvm::ArrayType>(t)) {
                for (uint64_t i = 0; i < at->getNumElements(); i++) {
                    count_sysv_arg_registers(at->getElementType(),
                        free_int_regs, free_sse_regs);
                }
            } else if (t->isVectorTy() || t->isFloatTy() || t->isDoubleTy()
                    || t->isFP128Ty()) {
                free_sse_regs = std::max(free_sse_regs - 1, 0);
            } else if (t->isPointerTy() || t->isIntegerTy()) {
                int n = t->isIntegerTy()
                    ? static_cast<int>((t->getIntegerBitWidth() + 63) / 64) : 1;
                free_int_regs = std::max(free_int_regs - n, 0);
            }
        }
    }

    LLVMUtils::CStructABI LLVMUtils::get_c_struct_abi() {
        llvm::Triple triple(compiler_options.target.empty()
            ? llvm::sys::getDefaultTargetTriple()
            : llvm::Triple::normalize(compiler_options.target));
        switch (triple.getArch()) {
            case llvm::Triple::x86_64:
                return triple.isOSWindows() ? CStructABI::X86_64_Win64
                    : CStructABI::X86_64_SysV;
            case llvm::Triple::aarch64:
            case llvm::Triple::aarch64_be:
                return CStructABI::AArch64;
            default:
                return CStructABI::Other;
        }
    }

    LLVMUtils::CComplex4ABI LLVMUtils::get_c_complex4_abi() {
        if (compiler_options.platform == Platform::Windows) {
            return CComplex4ABI::Int64;
        }
        if (get_c_struct_abi() == CStructABI::AArch64) {
            // A homogeneous floating-point aggregate, in two registers
            return CComplex4ABI::HFA;
        }
        return CComplex4ABI::Vector;
    }

    llvm::Type* LLVMUtils::get_c_complex4_arg_type() {
        switch (get_c_complex4_abi()) {
            case CComplex4ABI::Int64:
                return llvm::Type::getInt64Ty(context);
            case CComplex4ABI::HFA:
                return llvm::ArrayType::get(llvm::Type::getFloatTy(context), 2);
            case CComplex4ABI::Vector:
                break;
        }
        return FIXED_VECTOR_TYPE::get(llvm::Type::getFloatTy(context), 2);
    }

    static uint64_t abi_type_align(const llvm::DataLayout& dl, llvm::Type* t) {
#if LLVM_VERSION_MAJOR >= 11
        return dl.getABITypeAlign(t).value();
#else
        return dl.getABITypeAlignment(t);
#endif
    }

    bool LLVMUtils::bindc_value_struct_ptr_is_byval() {
        return get_c_struct_abi() == CStructABI::X86_64_SysV;
    }

    llvm::Type* LLVMUtils::get_bindc_value_struct_arg_type(llvm::StructType* st,
            int& free_int_regs, int& free_sse_regs) {
        const llvm::DataLayout& dl = module->getDataLayout();
        uint64_t size = dl.getTypeAllocSize(st);
        std::vector<std::pair<uint64_t, llvm::Type*>> fields;
        flatten_scalar_fields(st, 0, dl, fields);
        llvm::Type* i64 = llvm::Type::getInt64Ty(context);
        switch (get_c_struct_abi()) {
            case CStructABI::AArch64: {
                // A homogeneous floating point aggregate of up to four
                // members is passed in floating point registers, any other
                // structure of up to 16 bytes in general purpose registers,
                // a larger one as a pointer to a copy.
                bool hfa = !fields.empty() && fields.size() <= 4 &&
                    fields[0].second->isFloatingPointTy();
                for (auto &f : fields) {
                    hfa = hfa && f.second == fields[0].second;
                }
                if (hfa) {
                    return llvm::ArrayType::get(fields[0].second, fields.size());
                }
                if (size <= 8) {
                    return i64;
                }
                if (size <= 16) {
                    if (abi_type_align(dl, st) == 16) {
                        return llvm::Type::getInt128Ty(context);
                    }
                    return llvm::ArrayType::get(i64, 2);
                }
                return st->getPointerTo();
            }
            case CStructABI::X86_64_Win64: {
                // A structure of 1, 2, 4 or 8 bytes is passed as an
                // integer, any other one as a pointer to a copy.
                if (size == 1 || size == 2 || size == 4 || size == 8) {
                    return llvm::Type::getIntNTy(context, size * 8);
                }
                return st->getPointerTo();
            }
            case CStructABI::X86_64_SysV: {
                // A structure of up to 16 bytes is passed in registers by
                // the classes of its eightbytes: SSE if it holds only float
                // or double members, INTEGER otherwise. A larger one, one
                // with a long double member, or one whose eightbytes do not
                // all fit in the registers left, is passed in memory.
                if (size > 16) {
                    return st->getPointerTo();
                }
                if (fields.size() == 1 && fields[0].second->isFP128Ty()) {
                    if (free_sse_regs < 1) {
                        return st->getPointerTo();
                    }
                    free_sse_regs--;
                    return fields[0].second;
                }
                enum class EightbyteClass { None, Integer, SSE };
                EightbyteClass classes[2] = {EightbyteClass::None, EightbyteClass::None};
                bool has_double[2] = {false, false};
                int n_floats[2] = {0, 0};
                for (auto &f : fields) {
                    llvm::Type* t = f.second;
                    size_t eb = f.first / 8;
                    if (t->isFloatTy() || t->isDoubleTy()) {
                        if (classes[eb] == EightbyteClass::None) {
                            classes[eb] = EightbyteClass::SSE;
                        }
                        has_double[eb] = has_double[eb] || t->isDoubleTy();
                        n_floats[eb] += t->isFloatTy();
                    } else if (t->isIntegerTy() || t->isPointerTy()) {
                        size_t last = (f.first + dl.getTypeAllocSize(t) - 1) / 8;
                        for (size_t k = eb; k <= last && k < 2; k++) {
                            classes[k] = EightbyteClass::Integer;
                        }
                    } else {
                        return st->getPointerTo();
                    }
                }
                size_t n_eightbytes = (size + 7) / 8;
                int needed_int = 0, needed_sse = 0;
                std::vector<llvm::Type*> parts;
                for (size_t k = 0; k < n_eightbytes; k++) {
                    uint64_t bytes = std::min<uint64_t>(8, size - 8 * k);
                    if (classes[k] == EightbyteClass::SSE) {
                        needed_sse++;
                        if (has_double[k]) {
                            parts.push_back(llvm::Type::getDoubleTy(context));
                        } else if (n_floats[k] == 2) {
                            parts.push_back(FIXED_VECTOR_TYPE::get(
                                llvm::Type::getFloatTy(context), 2));
                        } else {
                            parts.push_back(llvm::Type::getFloatTy(context));
                        }
                    } else {
                        needed_int++;
                        parts.push_back(llvm::Type::getIntNTy(context, bytes * 8));
                    }
                }
                if (needed_int > free_int_regs || needed_sse > free_sse_regs) {
                    return st->getPointerTo();
                }
                free_int_regs -= needed_int;
                free_sse_regs -= needed_sse;
                if (parts.size() == 1) {
                    return parts[0];
                }
                return llvm::StructType::get(context, parts);
            }
            case CStructABI::Other: {
                break;
            }
        }
        return st->getPointerTo();
    }

    llvm::Value* LLVMUtils::bindc_value_struct_to_arg(llvm::Value* struct_ptr,
            llvm::StructType* st, llvm::Type* param_type) {
        const llvm::DataLayout& dl = module->getDataLayout();
        uint64_t size = dl.getTypeAllocSize(st);
        if (struct_ptr->getType() != st->getPointerTo()) {
            struct_ptr = builder->CreateBitCast(struct_ptr, st->getPointerTo());
        }
        if (param_type->isPointerTy()) {
            if (get_c_struct_abi() == CStructABI::Other) {
                return struct_ptr;
            }
            // The callee owns the copy it receives a pointer to
            llvm::AllocaInst* copy = CreateAlloca(st, nullptr, "bindc_value_copy");
            builder->CreateMemCpy(copy, llvm::MaybeAlign(), struct_ptr,
                llvm::MaybeAlign(), size);
            if (bindc_value_struct_ptr_is_byval()) {
                copy->setMetadata(bindc_byval_md, llvm::MDNode::get(context, {}));
            }
            return copy;
        }
        llvm::AllocaInst* coerced = CreateAlloca(param_type, nullptr,
            "bindc_value_coerced");
        builder->CreateMemCpy(coerced, llvm::MaybeAlign(), struct_ptr,
            llvm::MaybeAlign(), std::min<uint64_t>(size,
                dl.getTypeAllocSize(param_type)));
        return CreateLoad2(param_type, coerced);
    }

    llvm::Value* LLVMUtils::bindc_value_struct_from_arg(llvm::Value* arg,
            llvm::StructType* st, const std::string& name) {
        const llvm::DataLayout& dl = module->getDataLayout();
        llvm::AllocaInst* local = CreateAlloca(st, nullptr, name);
        llvm::AllocaInst* coerced = CreateAlloca(arg->getType(), nullptr,
            name + "_coerced");
        builder->CreateStore(arg, coerced);
        builder->CreateMemCpy(local, llvm::MaybeAlign(), coerced,
            llvm::MaybeAlign(), std::min<uint64_t>(dl.getTypeAllocSize(st),
                dl.getTypeAllocSize(arg->getType())));
        return local;
    }

    std::vector<llvm::Attribute> LLVMUtils::get_bindc_byval_attributes(llvm::Type* t) {
#if LLVM_VERSION_MAJOR >= 9
        llvm::Attribute byval = llvm::Attribute::getWithByValType(context, t);
#else
        // Before LLVM 9 byval takes its type from the pointer operand
        llvm::Attribute byval = llvm::Attribute::get(context, llvm::Attribute::ByVal);
#endif
        return {byval,
            llvm::Attribute::getWithAlignment(context, llvm::Align(std::max<uint64_t>(8,
                abi_type_align(module->getDataLayout(), t))))};
    }

    void LLVMUtils::add_bindc_byval_call_attributes(llvm::Module& m) {
        unsigned kind = context.getMDKindID(bindc_byval_md);
        std::vector<llvm::AllocaInst*> copies;
        for (llvm::Function &f : m) {
            for (llvm::BasicBlock &bb : f) {
                for (llvm::Instruction &inst : bb) {
                    if (llvm::AllocaInst* a = llvm::dyn_cast<llvm::AllocaInst>(&inst)) {
                        if (a->getMetadata(kind)) {
                            copies.push_back(a);
                        }
                        continue;
                    }
                    // The copy is also the destination of the memcpy
                    // that makes it
#if LLVM_VERSION_MAJOR >= 8
                    llvm::CallBase* call = llvm::dyn_cast<llvm::CallBase>(&inst);
#else
                    // Before LLVM 8 CallBase is a template; LFortran emits
                    // no invokes
                    llvm::CallInst* call = llvm::dyn_cast<llvm::CallInst>(&inst);
#endif
                    if (call == nullptr || llvm::isa<llvm::IntrinsicInst>(call)) {
                        continue;
                    }
#if LLVM_VERSION_MAJOR >= 8
                    unsigned n_args = call->arg_size();
#else
                    unsigned n_args = call->getNumArgOperands();
#endif
                    for (unsigned i = 0; i < n_args; i++) {
                        llvm::Value* arg = call->getArgOperand(i);
                        llvm::AllocaInst* a = llvm::dyn_cast<llvm::AllocaInst>(
                            arg->stripPointerCasts());
                        if (a == nullptr || !a->getMetadata(kind)) {
                            continue;
                        }
#if LLVM_VERSION_MAJOR < 15
                        // The parameter's structure type may be another
                        // one of the same layout
                        llvm::Type* t = arg->getType()->getPointerElementType();
#else
                        llvm::Type* t = a->getAllocatedType();
#endif
                        for (const llvm::Attribute &attr : get_bindc_byval_attributes(t)) {
                            call->addParamAttr(i, attr);
                        }
                    }
                }
            }
        }
        for (llvm::AllocaInst* a : copies) {
            a->setMetadata(kind, nullptr);
        }
    }

    llvm::Type* LLVMUtils::get_bindc_struct_return_type(llvm::StructType* st) {
        const llvm::DataLayout& dl = module->getDataLayout();
        if (dl.getTypeAllocSize(st) == 0) {
            return nullptr;
        }
        if (get_c_struct_abi() == CStructABI::X86_64_SysV) {
            std::vector<std::pair<uint64_t, llvm::Type*>> fields;
            flatten_scalar_fields(st, 0, dl, fields);
            if (fields.size() == 1 && fields[0].second->isX86_FP80Ty()) {
                return fields[0].second;
            }
        }
        // Return values have 2 integer and 2 SSE registers on x86-64 System V,
        // and follow the same aggregate classification as by-value arguments on
        // AArch64, x86-64 System V, and Windows x64; a pointer result means
        // returned via a hidden first `sret` parameter.
        int free_int_regs = 2, free_sse_regs = 2;
        llvm::Type* ret = get_bindc_value_struct_arg_type(
            st, free_int_regs, free_sse_regs);
        if (ret->isPointerTy()) {
            return nullptr;
        }
        return ret;
    }

    bool LLVMUtils::is_bindc_struct_sret_function(const ASR::Function_t& x,
            llvm::Module* module) {
        if (!ASRUtils::is_bindc_struct_return_function(&x)) {
            return false;
        }
        ASR::ttype_t* ret_type = ASRUtils::EXPR2VAR(x.m_return_var)->m_type;
        llvm::StructType* st = llvm::cast<llvm::StructType>(
            get_type_from_ttype_t_util(x.m_return_var, ret_type, module));
        return get_bindc_struct_return_type(st) == nullptr;
    }

    llvm::Value* LLVMUtils::bindc_struct_to_ret(llvm::Value* struct_ptr,
            llvm::StructType* st, llvm::Type* ret_type) {
        const llvm::DataLayout& dl = module->getDataLayout();
        uint64_t size = dl.getTypeAllocSize(st);
        uint64_t ret_size = dl.getTypeAllocSize(ret_type);
        if (struct_ptr->getType() != st->getPointerTo()) {
            struct_ptr = builder->CreateBitCast(struct_ptr, st->getPointerTo());
        }
        llvm::AllocaInst* coerced = CreateAlloca(ret_type, nullptr,
            "bindc_ret_coerced");
        if (size < ret_size) {
            builder->CreateStore(llvm::Constant::getNullValue(ret_type), coerced);
        }
        builder->CreateMemCpy(coerced, llvm::MaybeAlign(), struct_ptr,
            llvm::MaybeAlign(), std::min<uint64_t>(size, ret_size));
        return CreateLoad2(ret_type, coerced);
    }

    std::vector<llvm::Attribute> LLVMUtils::get_bindc_sret_attributes(llvm::Type* t) {
#if LLVM_VERSION_MAJOR >= 12
        llvm::Attribute sret = llvm::Attribute::getWithStructRetType(context, t);
#else
        llvm::Attribute sret = llvm::Attribute::get(context, llvm::Attribute::StructRet);
#endif
        return {sret,
            llvm::Attribute::getWithAlignment(context, llvm::Align(
                abi_type_align(module->getDataLayout(), t)))};
    }

    std::vector<llvm::Type*> LLVMUtils::convert_args(const ASR::Function_t& x, llvm::Module* module) {
        std::vector<llvm::Type*> args;
        // The x86-64 System V registers left for the arguments of a bind(c)
        // procedure (get_bindc_value_struct_arg_type)
        int free_int_regs = 6, free_sse_regs = 8;
        bool count_sysv_regs = false;
        if (ASRUtils::get_FunctionType(x)->m_abi == ASR::abiType::BindC) {
            for (size_t i = 0; i < x.n_args; i++) {
                ASR::symbol_t* s = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(x.m_args[i])->m_v);
                if (ASR::is_a<ASR::Variable_t>(*s) &&
                        LLVM::is_bindc_value_struct_dummy(
                            *ASR::down_cast<ASR::Variable_t>(s))) {
                    count_sysv_regs = get_c_struct_abi() == CStructABI::X86_64_SysV;
                    break;
                }
            }
            if (count_sysv_regs && is_bindc_struct_sret_function(x, module)) {
                // Hidden first sret pointer occupies rdi on x86-64 System V.
                free_int_regs--;
            }
        }
        for (size_t i=0; i<x.n_args; i++) {
            if (ASR::is_a<ASR::Variable_t>(*ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(x.m_args[i])->m_v))) {
                ASR::Variable_t *arg = ASRUtils::EXPR2VAR(x.m_args[i]);
                LCOMPILERS_ASSERT(ASRUtils::is_arg_dummy(arg->m_intent) || arg->m_intent == ASR::intentType::Local);
                // We pass all arguments as pointers for now, except
                // bind(C) value arguments and the VALUE dummies selected
                // by LLVM::is_value_dummy_passed_by_value(), which are
                // passed by value
                llvm::Type *type = nullptr, *type_original = nullptr;
                int n_dims = 0, a_kind = 4;
                bool is_array_type = false;
                ASR::ttype_t* arg_type_for_abi = arg->m_type;
                if (ASRUtils::get_FunctionType(x)->m_abi == ASR::abiType::BindC &&
                    ASRUtils::is_array(arg_type_for_abi)) {
                    arg_type_for_abi = ASRUtils::type_get_past_allocatable(
                        ASRUtils::type_get_past_pointer(arg_type_for_abi));
                }
                type_original = get_arg_type_from_ttype_t(x.m_args[i], arg_type_for_abi,
                    arg->m_type_declaration,
                    ASRUtils::get_FunctionType(x)->m_abi,
                    arg->m_abi, arg->m_storage, arg->m_value_attr,
                    n_dims, a_kind, is_array_type, arg->m_intent,
                    module, false);
                if (ASRUtils::get_FunctionType(x)->m_abi == ASR::abiType::BindC && is_array_type) {
                    // For bind(c) array dummies, handle
                    // based on the physical type specified in the ASR.
                    ASR::array_physical_typeType phys_type = ASRUtils::extract_physical_type(arg->m_type);
                    if (ASRUtils::is_bindc_string_dummy_with_descriptor(
                            *ASRUtils::get_FunctionType(x), *arg)) {
                        // The callee reads only the C descriptor's header.
                        type = cfi_scalar_descriptor->getPointerTo();
                    } else if (phys_type == ASR::array_physical_typeType::DescriptorArray ||
                        phys_type == ASR::array_physical_typeType::AssumedRankArray) {
                        // DescriptorArray / AssumedRankArray: pass pointer to descriptor struct
                        type = type_original->getPointerTo();
                    } else if (ASRUtils::is_character(*arg->m_type)) {
                        // PointerArray CHARACTER: use raw i8*
                        type = llvm::Type::getInt8Ty(context)->getPointerTo();
                    } else {
                        // PointerArray non-CHARACTER: use element pointer
                        type = type_original;
                    }
                    is_array_type = false;
                } else if (is_array_type) {
                    type = type_original->getPointerTo();
                } else if (ASRUtils::is_bindc_string_dummy_with_descriptor(
                        *ASRUtils::get_FunctionType(x), *arg)) {
                    type = cfi_scalar_descriptor->getPointerTo();
                } else if (LLVM::is_value_dummy_passed_by_value(*arg)) {
                    type = get_type_from_ttype_t_util(x.m_args[i], arg->m_type, module);
                } else if (ASRUtils::is_string_dummy_with_hidden_length(
                        *ASRUtils::get_FunctionType(x), *arg)) {
                    // The data pointer; the length is a hidden argument.
                    type = character_type;
                } else {
                    type = type_original;
                }
                if ( LLVM::is_procedure_dummy_passed_by_reference(*arg) ) {
                    type = type->getPointerTo();
                }
                if( LLVM::is_cptr_dummy_passed_by_reference(*arg) ) {
                    type = type->getPointerTo();
                }
                std::uint64_t m_h;
                std::string m_name = std::string(x.m_name);
                if( x.class_type == ASR::symbolType::Function ) {
                    ASR::Function_t* _func = (ASR::Function_t*)(&(x.base));
                    m_h = get_hash((ASR::asr_t*)_func);
                }
                if( is_array_type && !LLVM::is_llvm_pointer(*arg->m_type) ) {
                    if( ASRUtils::get_FunctionType(x)->m_abi == ASR::abiType::Source ) {
                        llvm::Type* orig_type = type_original;
                        type = arr_api->get_argument_type(orig_type, m_h, arg->m_name, arr_arg_type_cache);
                        is_array_type = false;
                    } else if( ASRUtils::get_FunctionType(x)->m_abi == ASR::abiType::Intrinsic &&
                        fname2arg_type.find(m_name) != fname2arg_type.end()) {
                        type = fname2arg_type[m_name].second;
                        is_array_type = false;
                    }
                }
                if (LLVM::is_bindc_value_struct_dummy(*arg)) {
                    type = get_bindc_value_struct_arg_type(
                        llvm::cast<llvm::StructType>(get_type_from_ttype_t_util(
                            x.m_args[i], arg->m_type, module)),
                        free_int_regs, free_sse_regs);
                } else if (count_sysv_regs) {
                    count_sysv_arg_registers(type, free_int_regs, free_sse_regs);
                }
                args.push_back(type);
            } else if (ASR::is_a<ASR::Function_t>(*ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(x.m_args[i])->m_v))) {
                /* This is likely a procedure passed as an argument. For the
                   type, we need to pass in a function pointer with the
                   correct call signature. */
                ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(
                    ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(
                    x.m_args[i])->m_v));
                llvm::Type* type = get_function_type(*fn, module)->getPointerTo();
                if (count_sysv_regs) {
                    count_sysv_arg_registers(type, free_int_regs, free_sse_regs);
                }
                args.push_back(type);
            } else {
                throw CodeGenError("Argument type not implemented");
            }
        }
        return args;
    }

    llvm::PointerType* LLVMUtils::get_opaque_procedure_ptr_type(const ASR::FunctionType_t &x,
            llvm::Module* module) {
        if (x.m_return_var_type == nullptr) {
            return llvm::FunctionType::get(llvm::Type::getVoidTy(context), {},
                false)->getPointerTo();
        }
        if (ASR::is_a<ASR::Complex_t>(*x.m_return_var_type)) {
            // Lowered as `get_function_type` lowers a complex result.
            int a_kind = ASR::down_cast<ASR::Complex_t>(x.m_return_var_type)->m_kind;
            llvm::Type* return_type = get_complex_return_type(a_kind);
            if (return_type == nullptr) {
                return llvm::FunctionType::get(llvm::Type::getVoidTy(context),
                    {getComplexType(a_kind, true)}, false)->getPointerTo();
            }
            return llvm::FunctionType::get(return_type, {}, false)->getPointerTo();
        }
        if (ASR::is_a<ASR::StructType_t>(*x.m_return_var_type)) {
            // Lowered as `get_function_type` lowers a derived-type result of
            // an opaque procedure. The type does not name the derived type.
            return llvm::FunctionType::get(llvm::Type::getVoidTy(context),
                {llvm::Type::getInt8Ty(context)->getPointerTo()}, false)->getPointerTo();
        }
        llvm::Type* return_type = get_type_from_ttype_t_util(nullptr,
            x.m_return_var_type, module);
        return llvm::FunctionType::get(return_type, {}, false)->getPointerTo();
    }

    llvm::Type* LLVMUtils::get_complex_return_type(int a_kind) {
        if (a_kind == 4) {
            if (get_c_complex4_abi() == CComplex4ABI::HFA) {
                // {float, float}
                return getComplexType(a_kind);
            }
            // i64 or <2 x float>, as the argument
            return get_c_complex4_arg_type();
        }
        LCOMPILERS_ASSERT(a_kind == 8 || a_kind == 10 || a_kind == 16)
        if (a_kind == 8 && compiler_options.platform == Platform::Windows) {
            return nullptr;
        }
        return getComplexType(a_kind);
    }

    llvm::FunctionType* LLVMUtils::get_function_type(const ASR::Function_t &x, llvm::Module* module) {
        llvm::Type *return_type;
        if (x.m_return_var) {
            ASR::ttype_t *return_var_type0 = ASRUtils::EXPR2VAR(x.m_return_var)->m_type;
            ASR::ttypeType return_var_type = return_var_type0->type;
            switch (return_var_type) {
                case (ASR::ttypeType::Integer) : {
                    int a_kind = checked_integer_cast<int>(ASR::down_cast<ASR::Integer_t>(return_var_type0)->m_kind);
                    return_type = getIntType(a_kind);
                    break;
                }
                case (ASR::ttypeType::UnsignedInteger) : {
                    int a_kind = checked_integer_cast<int>(ASR::down_cast<ASR::UnsignedInteger_t>(return_var_type0)->m_kind);
                    return_type = getIntType(a_kind);
                    break;
                }
                case (ASR::ttypeType::Real) : {
                    int a_kind = checked_integer_cast<int>(ASR::down_cast<ASR::Real_t>(return_var_type0)->m_kind);
                    return_type = getFPType(a_kind);
                    break;
                }
                case (ASR::ttypeType::Complex) : {
                    int a_kind = checked_integer_cast<int>(ASR::down_cast<ASR::Complex_t>(return_var_type0)->m_kind);
                    // Use platform-specific return type for both BindC and Source ABI
                    // to ensure ABI compatibility when calling via implicit interfaces
                    return_type = get_complex_return_type(a_kind);
                    if (return_type == nullptr) {
                        // pass as subroutine
                        std::vector<llvm::Type*> args = convert_args(x, module);
                        args.insert(args.begin(), getComplexType(a_kind, true));
                        llvm::FunctionType *function_type = llvm::FunctionType::get(
                                llvm::Type::getVoidTy(context), args, false);
                        return function_type;
                    }
                    break;
                }
                case (ASR::ttypeType::String) :
                    return_type = get_StringType(return_var_type0);
                    break;
                case (ASR::ttypeType::Logical) : {
                    int a_kind = checked_integer_cast<int>(ASR::down_cast<ASR::Logical_t>(return_var_type0)->m_kind);
                    return_type = getIntType(a_kind);
                    break;
                }
                case (ASR::ttypeType::CPtr) :
                    return_type = llvm::Type::getVoidTy(context)->getPointerTo();
                    break;
                case (ASR::ttypeType::Pointer) : {
                    ASR::ttype_t* contained_type = ASRUtils::get_contained_type(return_var_type0);
                    return_type = get_type_from_ttype_t_util(x.m_return_var, contained_type, module);
                    if (!ASR::is_a<ASR::FunctionType_t>(*contained_type)) {
                        return_type = return_type->getPointerTo();
                    }
                    break;
                }
                case (ASR::ttypeType::Allocatable) : {
                    return_type = get_type_from_ttype_t_util(x.m_return_var, ASRUtils::get_contained_type(return_var_type0), module);
                    return_type = ASRUtils::is_string_only(return_var_type0) ? return_type : return_type->getPointerTo();
                    break;
                }
                case (ASR::ttypeType::StructType) : {
                    if (ASRUtils::is_bare_implicit_interface(x)) {
                        // An opaque procedure keeps its result, while
                        // subroutine_from_function returns the result of
                        // its definition and of every interface it is
                        // referenced through in a last argument. Only its
                        // address is used, cast to those interfaces, so
                        // the result is an untyped pointer parameter, as
                        // in `get_opaque_procedure_ptr_type`.
                        return llvm::FunctionType::get(
                            llvm::Type::getVoidTy(context),
                            {llvm::Type::getInt8Ty(context)->getPointerTo()}, false);
                    }
                    if (ASRUtils::is_bindc_struct_return_function(&x)) {
                        llvm::StructType* st = llvm::cast<llvm::StructType>(
                            get_type_from_ttype_t_util(x.m_return_var, return_var_type0, module));
                        return_type = get_bindc_struct_return_type(st);
                        if (return_type == nullptr) {
                            std::vector<llvm::Type*> args = convert_args(x, module);
                            args.insert(args.begin(), st->getPointerTo());
                            return llvm::FunctionType::get(
                                llvm::Type::getVoidTy(context), args, false);
                        }
                        break;
                    }
                    throw CodeGenError("StructType return type not implemented yet");
                    break;
                }
                case (ASR::ttypeType::Tuple) : {
                    ASR::Tuple_t* asr_tuple = ASR::down_cast<ASR::Tuple_t>(return_var_type0);
                    std::string type_code = ASRUtils::get_type_code(asr_tuple->m_type,
                                                                    asr_tuple->n_type);
                    std::vector<llvm::Type*> llvm_el_types;
                    for( size_t i = 0; i < asr_tuple->n_type; i++ ) {
                        bool is_local_array_type = false, is_local_malloc_array_type = false;
                        bool is_local_list = false;
                        ASR::dimension_t* local_m_dims = nullptr;
                        int local_n_dims = 0;
                        int local_a_kind = -1;
                        ASR::storage_typeType local_m_storage = ASR::storage_typeType::Default;
                        llvm_el_types.push_back(get_type_from_ttype_t(x.m_return_var,
                                asr_tuple->m_type[i], nullptr, local_m_storage,
                                is_local_array_type, is_local_malloc_array_type,
                                is_local_list, local_m_dims, local_n_dims, local_a_kind, module));
                    }
                    return_type = tuple_api->get_tuple_type(type_code, llvm_el_types);
                    break;
                }
                case (ASR::ttypeType::List) : {
                    bool is_array_type = false, is_malloc_array_type = false;
                    bool is_list = true;
                    ASR::dimension_t *m_dims = nullptr;
                    ASR::storage_typeType m_storage = ASR::storage_typeType::Default;
                    int n_dims = 0, a_kind = -1;
                    ASR::List_t* asr_list = ASR::down_cast<ASR::List_t>(return_var_type0);
                    llvm::Type* el_llvm_type = get_type_from_ttype_t(x.m_return_var, asr_list->m_type, nullptr, m_storage,
                        is_array_type, is_malloc_array_type, is_list, m_dims, n_dims, a_kind, module);
                    int32_t type_size = -1;
                    if( LLVM::is_llvm_struct(asr_list->m_type) ||
                        ASR::is_a<ASR::String_t>(*asr_list->m_type) ||
                        ASRUtils::is_allocatable_descriptor_string(asr_list->m_type) ||
                        ASR::is_a<ASR::Complex_t>(*asr_list->m_type) ) {
                        llvm::DataLayout data_layout(module->getDataLayout());
                        type_size = static_cast<int32_t>(data_layout.getTypeAllocSize(el_llvm_type));
                    } else {
                        type_size = a_kind;
                    }
                    std::string el_type_code = ASRUtils::get_type_code(asr_list->m_type);
                    return_type = list_api->get_list_type(el_llvm_type, el_type_code, type_size);
                    break;
                }
                case (ASR::ttypeType::Dict) : {
                    ASR::Dict_t* asr_dict = ASR::down_cast<ASR::Dict_t>(return_var_type0);
                    std::string key_type_code = ASRUtils::get_type_code(asr_dict->m_key_type);
                    std::string value_type_code = ASRUtils::get_type_code(asr_dict->m_value_type);

                    bool is_local_array_type = false, is_local_malloc_array_type = false;
                    bool is_local_list = false;
                    ASR::dimension_t* local_m_dims = nullptr;
                    ASR::storage_typeType local_m_storage = ASR::storage_typeType::Default;
                    int local_n_dims = 0, local_a_kind = -1;

                    llvm::Type* key_llvm_type = get_type_from_ttype_t(x.m_return_var, asr_dict->m_key_type,
                        nullptr, local_m_storage, is_local_array_type, is_local_malloc_array_type,
                        is_local_list, local_m_dims, local_n_dims, local_a_kind, module);
                    llvm::Type* value_llvm_type = get_type_from_ttype_t(x.m_return_var, asr_dict->m_value_type,
                        nullptr, local_m_storage,is_local_array_type, is_local_malloc_array_type,
                        is_local_list, local_m_dims, local_n_dims, local_a_kind, module);
                    int32_t key_type_size = get_type_size(asr_dict->m_key_type, key_llvm_type, local_a_kind, module);
                    int32_t value_type_size = get_type_size(asr_dict->m_value_type, value_llvm_type, local_a_kind, module);

                    set_dict_api(asr_dict);

                    return_type = dict_api->get_dict_type(key_type_code, value_type_code, key_type_size,value_type_size, key_llvm_type, value_llvm_type);
                    break;
                }
                case (ASR::ttypeType::Set) : {
                    ASR::Set_t* asr_set = ASR::down_cast<ASR::Set_t>(return_var_type0);
                    std::string el_type_code = ASRUtils::get_type_code(asr_set->m_type);

                    bool is_local_array_type = false, is_local_malloc_array_type = false;
                    bool is_local_list = false;
                    ASR::dimension_t* local_m_dims = nullptr;
                    ASR::storage_typeType local_m_storage = ASR::storage_typeType::Default;
                    int local_n_dims = 0, local_a_kind = -1;

                    llvm::Type* el_llvm_type = get_type_from_ttype_t(x.m_return_var, asr_set->m_type,
                        nullptr, local_m_storage, is_local_array_type, is_local_malloc_array_type,
                        is_local_list, local_m_dims, local_n_dims, local_a_kind, module);
                    int32_t el_type_size = get_type_size(asr_set->m_type, el_llvm_type, local_a_kind, module);

                    set_set_api(asr_set);

                    return_type = set_api->get_set_type(el_type_code, el_type_size, el_llvm_type);
                    break;
                }
                default :
                    throw CodeGenError("Type not implemented " + ASRUtils::type_to_str_python_expr(return_var_type0, x.m_return_var));
            }
        } else {
            return_type = llvm::Type::getVoidTy(context);
        }
        std::vector<llvm::Type*> args = convert_args(x, module);
        llvm::FunctionType *function_type = llvm::FunctionType::get(
                return_type, args, false);
        return function_type;
    }

    llvm::Value* LLVMUtils::complex_function_return_abi_to_internal(llvm::Value* tmp,
            ASR::ttype_t* return_var_type0) {
        LCOMPILERS_ASSERT(ASR::is_a<ASR::Complex_t>(*return_var_type0));
        int a_kind = checked_integer_cast<int>(ASR::down_cast<ASR::Complex_t>(return_var_type0)->m_kind);
        if (a_kind != 4 || get_c_complex4_abi() == CComplex4ABI::HFA) {
            // already {float, float}
            return tmp;
        }
        // tmp is i64 or <2 x float>, have to convert to {float, float}
        llvm::Type* type_fx2 = get_complex_return_type(a_kind);
        llvm::AllocaInst *p_fx2 = CreateAlloca(type_fx2, nullptr, "complex_ret_tmp");
        builder->CreateStore(tmp, p_fx2);
        // Convert the pointer to {float,float}* using bitcast
        tmp = builder->CreateBitCast(p_fx2, complex_type_4->getPointerTo());
        // Convert {float,float}* to {float,float}
        tmp = CreateLoad2(complex_type_4, tmp);
        return tmp;
    }

    std::vector<llvm::Type*> LLVMUtils::convert_args(ASR::Function_t* fn, ASR::FunctionType_t* x) {
        std::vector<llvm::Type*> args;
        for (size_t i=0; i < x->n_arg_types; i++) {
            llvm::Type *type = nullptr, *type_original = nullptr;
            int n_dims = 0, a_kind = 4;
            bool is_array_type = false;
            type_original = get_arg_type_from_ttype_t(fn->m_args[i], x->m_arg_types[i],
                nullptr, x->m_abi, x->m_abi, ASR::storage_typeType::Default,
                false, n_dims, a_kind, is_array_type, ASR::intentType::Unspecified,
                module, false);
            if( is_array_type ) {
                type = type_original->getPointerTo();
            } else {
                type = type_original;
            }
            args.push_back(type);
        }
        return args;
    }

    llvm::Type* LLVMUtils::get_type_from_ttype_t(ASR::expr_t* arg_expr, ASR::ttype_t* asr_type,
        ASR::symbol_t *type_declaration, ASR::storage_typeType m_storage,
        bool& is_array_type, bool& is_malloc_array_type, bool& is_list,
        ASR::dimension_t*& m_dims, int& n_dims, int& a_kind, llvm::Module* module,
        ASR::abiType m_abi) {
        llvm::Type* llvm_type = nullptr;

        #define handle_llvm_pointers1()                                     \
            llvm_type = get_type_from_ttype_t(arg_expr, t2, type_declaration, m_storage,       \
                is_array_type, is_malloc_array_type, is_list, m_dims,       \
                n_dims, a_kind, module, m_abi);                             \
            if( !is_pointer_ ) {                                            \
                llvm_type = llvm_type->getPointerTo();                      \
            }                                                               \

        switch (asr_type->type) {
            case ASR::ttypeType::Array: {
                ASR::Array_t* v_type = ASR::down_cast<ASR::Array_t>(asr_type);
                m_dims = v_type->m_dims;
                n_dims = checked_integer_cast<int>(v_type->n_dims);
                a_kind = ASRUtils::extract_kind_from_ttype_t(v_type->m_type);
                                switch( v_type->m_physical_type ) {
                    case ASR::array_physical_typeType::DescriptorArray: {
                        is_array_type = true;
                        llvm::Type* el_type = get_el_type(arg_expr, v_type->m_type, module,
                            type_declaration);
                        llvm_type = arr_api->get_array_type(arg_expr, asr_type, el_type,
                            false, type_declaration);
                        break;
                    }
                    case ASR::array_physical_typeType::PointerArray:
                    case ASR::array_physical_typeType::UnboundedPointerArray : {
                        llvm_type = get_el_type(arg_expr, v_type->m_type, module,
                            type_declaration);
                        llvm_type = ASRUtils::is_character(*v_type->m_type) ? llvm_type
                            : llvm_type->getPointerTo();
                        break;
                    }
                    case ASR::array_physical_typeType::FixedSizeArray: {
                        LCOMPILERS_ASSERT(ASRUtils::is_fixed_size_array(v_type->m_dims, v_type->n_dims));
                        llvm_type = llvm::ArrayType::get(get_el_type(arg_expr, v_type->m_type, module,
                                            type_declaration),
                                        ASRUtils::get_fixed_size_of_array(
                                            v_type->m_dims, v_type->n_dims));
                        break;
                    }
                    case ASR::array_physical_typeType::SIMDArray: {
                        llvm::Type* el_ty = get_el_type(arg_expr, v_type->m_type, module,
                            type_declaration);
                        int64_t simd_len = ASRUtils::get_fixed_size_of_array(
                            v_type->m_dims, v_type->n_dims);
                        if (simd_len <= 0) {
                            llvm_type = llvm::ArrayType::get(el_ty, 0);
                        } else {
#if LLVM_VERSION_MAJOR >= 11
                            llvm_type = llvm::VectorType::get(el_ty, checked_integer_cast<unsigned>(simd_len), false);
#else
                            llvm_type = llvm::VectorType::get(el_ty, simd_len);
#endif
                        }
                        break;
                    }
                    case ASR::array_physical_typeType::StringArraySinglePointer: {
                        llvm_type = character_type;
                        break;
                    }
                    case ASR::array_physical_typeType::AssumedRankArray: {
                        llvm::Type* el_type = get_el_type(arg_expr, v_type->m_type, module,
                            type_declaration);
                        llvm_type = arr_api->get_array_type(arg_expr, asr_type, el_type,
                            false, type_declaration);
                        is_array_type = true;
                        break;
                    }
                    default: {
                        LCOMPILERS_ASSERT(false);
                    }
                }
                break ;
            }
            case (ASR::ttypeType::Integer) : {
                ASR::Integer_t* v_type = ASR::down_cast<ASR::Integer_t>(asr_type);
                a_kind = checked_integer_cast<int>(v_type->m_kind);
                llvm_type = getIntType(a_kind);
                break;
            }
            case (ASR::ttypeType::UnsignedInteger) : {
                ASR::UnsignedInteger_t* v_type = ASR::down_cast<ASR::UnsignedInteger_t>(asr_type);
                a_kind = checked_integer_cast<int>(v_type->m_kind);
                // LLVM does not distinguish signed and unsigned integer types
                // Only integer operations can be signed/unsigned
                llvm_type = getIntType(a_kind);
                break;
            }
            case (ASR::ttypeType::Real) : {
                ASR::Real_t* v_type = ASR::down_cast<ASR::Real_t>(asr_type);
                a_kind = checked_integer_cast<int>(v_type->m_kind);
                llvm_type = getFPType(a_kind);
                break;
            }
            case (ASR::ttypeType::Complex) : {
                ASR::Complex_t* v_type = ASR::down_cast<ASR::Complex_t>(asr_type);
                a_kind = checked_integer_cast<int>(v_type->m_kind);
                llvm_type = getComplexType(a_kind);
                break;
            }
            case (ASR::ttypeType::String) : {
                ASR::String_t* v_type = ASR::down_cast<ASR::String_t>(asr_type);
                a_kind = checked_integer_cast<int>(v_type->m_kind);
                llvm_type = get_StringType(asr_type);
                break;
            }
            case (ASR::ttypeType::Logical) : {
                ASR::Logical_t* v_type = ASR::down_cast<ASR::Logical_t>(asr_type);
                a_kind = checked_integer_cast<int>(v_type->m_kind);
                llvm_type = getIntType(a_kind);
                break;
            }
            case (ASR::ttypeType::StructType) : {
                if (type_declaration) {
                    type_declaration = ASRUtils::symbol_get_past_external(type_declaration);
                    if (ASR::down_cast<ASR::StructType_t>(asr_type)->m_is_cstruct) {
                        llvm_type = getStructType(ASR::down_cast<ASR::Struct_t>(type_declaration),
                                                  module,
                                                  LLVM::is_llvm_pointer(*asr_type));
                    } else {
                        llvm_type = getClassType(ASR::down_cast<ASR::Struct_t>(type_declaration),
                                                 LLVM::is_llvm_pointer(*asr_type));
                    }
                } else if (arg_expr) {
                    ASR::symbol_t* struct_sym = ASRUtils::symbol_get_past_external(
                        ASRUtils::get_struct_sym_from_struct_expr(arg_expr));
                    if (struct_sym != nullptr) {
                        if (ASR::down_cast<ASR::StructType_t>(asr_type)->m_is_cstruct) {
                            llvm_type = getStructType(
                                ASR::down_cast<ASR::Struct_t>(struct_sym),
                                module,
                                LLVM::is_llvm_pointer(*asr_type));
                        } else {
                            llvm_type = getClassType(
                                ASR::down_cast<ASR::Struct_t>(struct_sym),
                                LLVM::is_llvm_pointer(*asr_type));
                        }
                    } else {
                        ASR::StructType_t* st = ASR::down_cast<ASR::StructType_t>(asr_type);
                        std::vector<llvm::Type*> member_types;
                        for (size_t i = 0; i < st->n_data_member_types; i++) {
                            member_types.push_back(get_type_from_ttype_t_util(
                                st->m_data_member_types[i], nullptr, module));
                        }
                        llvm_type = llvm::StructType::get(context, member_types);
                    }
                } else {
                    ASR::StructType_t* st = ASR::down_cast<ASR::StructType_t>(asr_type);
                    std::vector<llvm::Type*> member_types;
                    for (size_t i = 0; i < st->n_data_member_types; i++) {
                        member_types.push_back(get_type_from_ttype_t_util(
                            st->m_data_member_types[i], nullptr, module));
                    }
                    llvm_type = llvm::StructType::get(context, member_types);
                }
                break;
            }
            case (ASR::ttypeType::UnionType) : {
                llvm_type = getUnion(ASR::down_cast<ASR::Union_t>(
                                                ASRUtils::symbol_get_past_external(arg_expr
                                                    ? ASRUtils::get_union_sym_from_union_expr(arg_expr) : type_declaration)),
                                            module,
                                            LLVM::is_llvm_pointer(*asr_type));
                break;
            }
            case (ASR::ttypeType::Pointer) : {
                ASR::ttype_t *t2 = ASR::down_cast<ASR::Pointer_t>(asr_type)->m_type;
                bool is_pointer_;
                if (ASR::is_a<ASR::FunctionType_t>(*t2)) {
                    // Pointer(FunctionType) returns the same LLVM type as FunctionType
                    is_pointer_ = true;
                } else {
                    is_pointer_ = (ASR::is_a<ASR::String_t>(*t2) && m_abi != ASR::abiType::BindC) ||
                        (ASR::is_a<ASR::Array_t>(*t2) &&
                         (ASR::down_cast<ASR::Array_t>(t2)->m_physical_type ==
                              ASR::array_physical_typeType::DescriptorArray ||
                          ASR::down_cast<ASR::Array_t>(t2)->m_physical_type ==
                              ASR::array_physical_typeType::AssumedRankArray));
                }
                is_malloc_array_type = ASRUtils::is_array(t2);
                handle_llvm_pointers1()
                break;
            }
            case (ASR::ttypeType::Allocatable) : {
                ASR::ttype_t *t2 = ASR::down_cast<ASR::Allocatable_t>(asr_type)->m_type;
                bool is_pointer_ = (ASR::is_a<ASR::String_t>(*t2) && m_abi != ASR::abiType::BindC) ||
                    (ASR::is_a<ASR::Array_t>(*t2) &&
                     (ASR::down_cast<ASR::Array_t>(t2)->m_physical_type ==
                          ASR::array_physical_typeType::DescriptorArray ||
                      ASR::down_cast<ASR::Array_t>(t2)->m_physical_type ==
                          ASR::array_physical_typeType::AssumedRankArray));
                is_malloc_array_type = ASRUtils::is_array(t2);
                handle_llvm_pointers1()
                break;
            }
            case (ASR::ttypeType::Reference) : {
                // The address of a variable of the referenced type: what
                // llvm_symtab holds for such a variable, the pointer to its
                // storage.
                bool is_array_type_ = false, is_malloc_array_type_ = false;
                bool is_list_ = false;
                ASR::dimension_t* m_dims_ = nullptr;
                int n_dims_ = 0, a_kind_ = 0;
                // The member declares the interface of a procedure it
                // refers to.
                ASR::symbol_t* referenced_declaration = type_declaration;
                if (referenced_declaration == nullptr && arg_expr != nullptr &&
                        ASR::is_a<ASR::Var_t>(*arg_expr)) {
                    ASR::symbol_t* member = ASRUtils::symbol_get_past_external(
                        ASR::down_cast<ASR::Var_t>(arg_expr)->m_v);
                    if (ASR::is_a<ASR::Variable_t>(*member)) {
                        referenced_declaration =
                            ASR::down_cast<ASR::Variable_t>(member)->m_type_declaration;
                    }
                }
                llvm_type = get_type_from_ttype_t(arg_expr,
                    ASR::down_cast<ASR::Reference_t>(asr_type)->m_type,
                    referenced_declaration, m_storage, is_array_type_,
                    is_malloc_array_type_, is_list_, m_dims_, n_dims_, a_kind_,
                    module, m_abi)->getPointerTo();
                break;
            }
            case (ASR::ttypeType::List) : {
                is_list = true;
                ASR::List_t* asr_list = ASR::down_cast<ASR::List_t>(asr_type);
                llvm::Type* el_llvm_type = get_type_from_ttype_t(arg_expr, asr_list->m_type, type_declaration, m_storage,
                                                                 is_array_type, is_malloc_array_type,
                                                                 is_list, m_dims, n_dims,
                                                                 a_kind, module, m_abi);
                llvm_type = get_list_type(el_llvm_type, asr_list->m_type, a_kind, module);
                break;
            }
            case (ASR::ttypeType::Dict): {
                llvm_type = get_dict_type(arg_expr, asr_type, module, type_declaration);
                break;
            }
            case (ASR::ttypeType::Set): {
                llvm_type = get_set_type(arg_expr, asr_type, module, type_declaration);
                break;
            }
            case (ASR::ttypeType::Tuple) : {
                ASR::Tuple_t* asr_tuple = ASR::down_cast<ASR::Tuple_t>(asr_type);
                std::string type_code = ASRUtils::get_type_code(asr_tuple->m_type,
                                                                asr_tuple->n_type);
                std::vector<llvm::Type*> llvm_el_types;
                for( size_t i = 0; i < asr_tuple->n_type; i++ ) {
                    bool is_local_array_type = false, is_local_malloc_array_type = false;
                    bool is_local_list = false;
                    ASR::dimension_t* local_m_dims = nullptr;
                    int local_n_dims = 0;
                    int local_a_kind = -1;
                    ASR::storage_typeType local_m_storage = ASR::storage_typeType::Default;
                    llvm_el_types.push_back(get_type_from_ttype_t(arg_expr, asr_tuple->m_type[i], type_declaration, local_m_storage,
                        is_local_array_type, is_local_malloc_array_type,
                        is_local_list, local_m_dims, local_n_dims, local_a_kind, module, m_abi));
                }
                llvm_type = tuple_api->get_tuple_type(type_code, llvm_el_types);
                break;
            }
            case (ASR::ttypeType::CPtr) : {
                a_kind = 8;
                llvm_type = llvm::Type::getVoidTy(context)->getPointerTo();
                break;
            }
            case (ASR::ttypeType::EnumType) : {
                llvm_type = llvm::Type::getInt32Ty(context);
                break ;
            }
            case (ASR::ttypeType::FunctionType) : {
                if( type_declaration ) {
                    ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(
                        ASRUtils::symbol_get_past_external(type_declaration));
                    llvm_type = get_function_type(*fn, module)->getPointerTo();
                } else {
                    const ASR::Function_t* fn_from_expr = nullptr;
                    if (arg_expr) {
                        fn_from_expr = ASRUtils::get_function_from_expr(arg_expr);
                    }
                    if (fn_from_expr) {
                        llvm_type = get_function_type(*fn_from_expr, module)->getPointerTo();
                    } else if (ASRUtils::is_opaque_procedure_type(asr_type)) {
                        llvm_type = get_opaque_procedure_ptr_type(
                            *ASR::down_cast<ASR::FunctionType_t>(asr_type), module);
                    } else {
                        // For implicit interfaces / null procedure pointers, arg_expr
                        // can be null or not resolve to a concrete Function_t.
                        ASR::FunctionType_t* ft = ASR::down_cast<ASR::FunctionType_t>(asr_type);
                        llvm::Type* return_type = ft->m_return_var_type != nullptr
                            ? get_type_from_ttype_t_util(nullptr, ft->m_return_var_type, module)
                            : llvm::Type::getVoidTy(context);
                        std::vector<llvm::Type*> arg_types;
                        arg_types.reserve(ft->n_arg_types);
                        for (size_t i = 0; i < ft->n_arg_types; i++) {
                            llvm::Type* arg_t = get_type_from_ttype_t_util(nullptr, ft->m_arg_types[i], module);
                            arg_types.push_back(arg_t->getPointerTo());
                        }
                        llvm::FunctionType* fn_type = llvm::FunctionType::get(
                            return_type, arg_types, false);
                        llvm_type = fn_type->getPointerTo();
                    }
                }
                break;
            }
            default :
                throw CodeGenError("Support for type " + ASRUtils::type_to_str_fortran_expr(asr_type, arg_expr) +
                                   " not yet implemented.");
        }
        return llvm_type;
    }

    llvm::Type* LLVMUtils::get_type_from_ttype_t_util(ASR::expr_t* expr, ASR::ttype_t* asr_type,
        llvm::Module* module, ASR::abiType asr_abi) {
        ASR::storage_typeType m_storage_local = ASR::storage_typeType::Default;
        bool is_array_type_local, is_malloc_array_type_local;
        bool is_list_local;
        ASR::dimension_t* m_dims_local;
        int n_dims_local = 0, a_kind_local = 0;
        return get_type_from_ttype_t(expr, asr_type, nullptr, m_storage_local, is_array_type_local,
                                     is_malloc_array_type_local, is_list_local,
                                     m_dims_local, n_dims_local, a_kind_local, module, asr_abi);
    }

    // TODO: rename this function to get_type_from_ttype_t_util_symbol
    llvm::Type* LLVMUtils::get_type_from_ttype_t_util(ASR::ttype_t* asr_type, ASR::symbol_t* type_decl,
        llvm::Module* module, ASR::abiType asr_abi) {
        ASR::storage_typeType m_storage_local = ASR::storage_typeType::Default;
        bool is_array_type_local, is_malloc_array_type_local;
        bool is_list_local;
        ASR::dimension_t* m_dims_local;
        int n_dims_local = 0, a_kind_local = 0;
        return get_type_from_ttype_t(nullptr, asr_type, type_decl, m_storage_local, is_array_type_local,
                                     is_malloc_array_type_local, is_list_local,
                                     m_dims_local, n_dims_local, a_kind_local, module, asr_abi);
    }

    llvm::Value* LLVMUtils::create_gep2(llvm::Type *t, llvm::Value* ds, int idx) {
#if defined(WITH_LFORTRAN_ASSERT) && LLVM_VERSION_MAJOR < 15
        // Assertion: Verify type consistency to catch bugs early
        // The GEP target type 't' should match the pointee type of 'ds'
        // Note: LLVM 15+ uses opaque pointers, so getPointerElementType() doesn't exist
        // and this type of bug cannot occur.
        LCOMPILERS_ASSERT(ds->getType()->isPointerTy())
        llvm::Type* ds_pointee_type = ds->getType()->getPointerElementType();
        // For struct types, the target type must match the pointer's pointee type
        if (ds_pointee_type != t) {
            std::string target_type_str = LLVM::get_type_as_string(t);
            std::string pointee_type_str = LLVM::get_type_as_string(ds_pointee_type);
            LCOMPILERS_ASSERT_MSG(ds_pointee_type == t,
                "Type mismatch in create_gep2: GEP target type does not match pointer's pointee type. "
                "This would cause crashes in LLVM <= 8 constant folder. "
                "Target type: " + target_type_str +
                ", Pointer pointee type: " + pointee_type_str);
        }

        // Verify index is within bounds for struct types
        if (llvm::isa<llvm::StructType>(t)) {
            llvm::StructType* struct_type = llvm::cast<llvm::StructType>(t);
            [[maybe_unused]] unsigned num_elements = struct_type->getNumElements();
            LCOMPILERS_ASSERT_MSG(idx >= 0 && (unsigned)idx < num_elements,
                "Index out of bounds in create_gep2: index " + std::to_string(idx) +
                " is out of range for struct with " + std::to_string(num_elements) + " elements");
        }
#elif defined(WITH_LFORTRAN_ASSERT) && LLVM_VERSION_MAJOR >= 15
        // LLVM 15+ uses opaque pointers - no type confusion possible
        // Only validate bounds for struct types
        if (llvm::isa<llvm::StructType>(t)) {
            llvm::StructType* struct_type = llvm::cast<llvm::StructType>(t);
            unsigned num_elements = struct_type->getNumElements();
            LCOMPILERS_ASSERT_MSG(idx >= 0 && (unsigned)idx < num_elements,
                "Index out of bounds in create_gep2: index " + std::to_string(idx) +
                " is out of range for struct with " + std::to_string(num_elements) + " elements");
        }
#endif

        std::vector<llvm::Value*> idx_vec = {
        llvm::ConstantInt::get(context, llvm::APInt(32, 0)),
        llvm::ConstantInt::get(context, llvm::APInt(32, idx))};
        return LLVMUtils::CreateGEP2(t, ds, idx_vec);
    }

    llvm::Value* LLVMUtils::create_gep2(llvm::Type *t, llvm::Value* ds, llvm::Value* idx) {
        std::vector<llvm::Value*> idx_vec = {
        llvm::ConstantInt::get(context, llvm::APInt(32, 0)),
        idx};
        return LLVMUtils::CreateGEP2(t, ds, idx_vec);
    }

    llvm::Value* LLVMUtils::create_ptr_gep2(llvm::Type* type, llvm::Value* ptr, int idx) {
        std::vector<llvm::Value*> idx_vec = {
        llvm::ConstantInt::get(context, llvm::APInt(32, idx, true))};
        return LLVMUtils::CreateInBoundsGEP2(type, ptr, idx_vec);
    }

    llvm::Value* LLVMUtils::create_ptr_gep2(llvm::Type* type, llvm::Value* ptr, llvm::Value* idx) {
        std::vector<llvm::Value*> idx_vec = {idx};
        return LLVMUtils::CreateInBoundsGEP2(type, ptr, idx_vec);
    }

    llvm::AllocaInst* LLVMUtils::CreateAlloca(llvm::Type* type,
            llvm::Value* size, std::string Name, bool
#if LLVM_VERSION_MAJOR >= 15
            is_llvm_ptr
#else
            /*is_llvm_ptr*/
#endif
        ) {
        llvm::BasicBlock &entry_block = builder->GetInsertBlock()->getParent()->getEntryBlock();
        llvm::IRBuilder<> builder0(context);
        builder0.SetInsertPoint(&entry_block, entry_block.getFirstInsertionPt());
        llvm::AllocaInst *alloca;
#if LLVM_VERSION_MAJOR >= 15
        llvm::Type *type_ = is_llvm_ptr ? type->getPointerTo() : type;
#else
        llvm::Type *type_ = type;
#endif
        if (Name != "") {
            alloca = builder0.CreateAlloca(type_, size, Name);
        } else {
            alloca = builder0.CreateAlloca(type_, size);
        }
        return alloca;
    }

    llvm::AllocaInst* LLVMUtils::CreateAlloca(llvm::IRBuilder<> &builder,
            llvm::Type* type, llvm::Value* size, std::string Name, bool
#if LLVM_VERSION_MAJOR >= 15
            is_llvm_ptr
#else
            /*is_llvm_ptr*/
#endif
        ) {
        llvm::AllocaInst *alloca;
#if LLVM_VERSION_MAJOR >= 15
        llvm::Type *type_ = is_llvm_ptr ? type->getPointerTo() : type;
#else
        llvm::Type *type_ = type;
#endif
        if (Name != "") {
            alloca = builder.CreateAlloca(type_, size, Name);
        } else {
            alloca = builder.CreateAlloca(type_, size);
        }
        return alloca;
    }

    llvm::Value* LLVMUtils::allocate_zeroed_bytes(llvm::Value* size) {
        llvm::Value* malloc_ptr = LLVMArrUtils::lfortran_malloc(context, *module, *builder, size);
        builder->CreateMemSet(malloc_ptr, llvm::ConstantInt::get(
            context, llvm::APInt(8, 0)), size, llvm::MaybeAlign());
        return malloc_ptr;
    }

    llvm::Value* LLVMUtils::alloc_zeroed_type(llvm::Type* type) {
        llvm::DataLayout data_layout(module->getDataLayout());
        uint64_t type_size = data_layout.getTypeAllocSize(type);
        llvm::Value* mem = allocate_zeroed_bytes(
            llvm::ConstantInt::get(context, llvm::APInt(64, type_size)));
        return builder->CreateBitCast(mem, type->getPointerTo());
    }

    llvm::Value* LLVMUtils::get_class_array_wrapper(llvm::Type* desc_type,
            llvm::Value* desc, llvm::Type* wrapper_type) {
        llvm::PointerType* wrapper_ptr_type = wrapper_type->getPointerTo();
        llvm::Value* wrapper = CreateAlloca(wrapper_ptr_type, nullptr,
            "class_array_wrapper");
        builder->CreateStore(llvm::ConstantPointerNull::get(wrapper_ptr_type),
            wrapper);
        create_if_else(builder->CreateIsNotNull(desc), [&]() {
            builder->CreateStore(CreateLoad2(wrapper_ptr_type,
                create_gep2(desc_type, desc, 0)), wrapper);
        }, []() {});
        return CreateLoad2(wrapper_ptr_type, wrapper);
    }

    llvm::Value* LLVMUtils::reuse_or_alloc_class_array_wrapper(
            llvm::Value* wrapper, llvm::Type* wrapper_type) {
        llvm::PointerType* wrapper_ptr_type = wrapper_type->getPointerTo();
        llvm::Value* owned_wrapper = CreateAlloca(wrapper_ptr_type, nullptr,
            "owned_class_array_wrapper");
        builder->CreateStore(wrapper, owned_wrapper);
        create_if_else(builder->CreateIsNull(wrapper), [&]() {
            builder->CreateStore(alloc_zeroed_type(wrapper_type), owned_wrapper);
        }, []() {});
        return CreateLoad2(wrapper_ptr_type, owned_wrapper);
    }

    llvm::Value* LLVMUtils::get_or_alloc_class_array_wrapper(llvm::Type* desc_type,
            llvm::Value* desc, llvm::Type* wrapper_type) {
        return reuse_or_alloc_class_array_wrapper(
            get_class_array_wrapper(desc_type, desc, wrapper_type), wrapper_type);
    }

    LLVMUtils::UpolyWrapperFields LLVMUtils::extract_upoly_wrapper(
            llvm::Value* wrapper, llvm::Type* wrapper_type) {
        UpolyWrapperFields f;
        f.vptr = CreateLoad2(vptr_type,
            builder->CreateBitCast(wrapper, vptr_type->getPointerTo()));
        f.data = CreateLoad2(i8_ptr, create_gep2(wrapper_type, wrapper, 1));
        f.elem_size = get_class_type_size_from_vptr(f.vptr);
        llvm::FunctionType* fnTy = struct_copy_functype;
        llvm::PointerType* fnPtrTy = llvm::PointerType::get(fnTy, 0);
        f.copy_fn = CreateLoad2(
            llvm::FunctionType::get(getIntType(4), {}, true)->getPointerTo(),
            f.vptr);
        f.copy_fn = builder->CreateBitCast(f.copy_fn, fnPtrTy);
        return f;
    }

    llvm::Value* LLVMUtils::allocate_string_descriptor_on_heap(llvm::Type* string_desc_type) {
        return alloc_zeroed_type(string_desc_type);
    }

    void LLVMUtils::ensure_string_descriptor_on_heap(llvm::Type* array_desc_type, llvm::Value* array_desc,
        llvm::Type* string_desc_type) {
        llvm::Value* data_ptr_ptr = arr_api->get_pointer_to_data(array_desc_type, array_desc);
        llvm::Value* str_desc = CreateLoad2(string_desc_type->getPointerTo(), data_ptr_ptr);
        llvm::Value* str_desc_null = builder->CreateICmpEQ(
            builder->CreatePtrToInt(str_desc, llvm::Type::getInt64Ty(context)),
            llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 0)));
        create_if_else(str_desc_null, [&]() {
            llvm::Value* new_str_desc = allocate_string_descriptor_on_heap(string_desc_type);
            builder->CreateStore(new_str_desc, data_ptr_ptr);
        }, [](){});
    }

    void LLVMUtils::copy_to_own_string_descriptor(llvm::Type* array_desc_type, llvm::Value* array_desc,
        llvm::Type* string_desc_type, llvm::Value* src_str_desc) {
        llvm::Value* own_str_desc = CreateLoad2(string_desc_type->getPointerTo(),
            arr_api->get_pointer_to_data(array_desc_type, array_desc));
        builder->CreateStore(CreateLoad2(string_desc_type, src_str_desc), own_str_desc);
    }

    void LLVMUtils::disassociate_own_string_descriptor(llvm::Type* array_desc_type, llvm::Value* array_desc,
        llvm::Type* string_desc_type) {
        llvm::Value* own_str_desc = CreateLoad2(string_desc_type->getPointerTo(),
            arr_api->get_pointer_to_data(array_desc_type, array_desc));
        builder->CreateStore(llvm::ConstantPointerNull::get(i8_ptr),
            create_gep2(string_desc_type, own_str_desc, 0));
    }

    llvm::Value* LLVMUtils::ensure_array_descriptor_on_heap(ASR::expr_t* expr, ASR::ttype_t* array_type,
        llvm::Type* desc_type, llvm::Value* desc_ptr) {
        llvm::Value* desc = CreateLoad2(desc_type->getPointerTo(), desc_ptr);
        llvm::Value* desc_is_null = builder->CreateICmpEQ(
            builder->CreatePtrToInt(desc, llvm::Type::getInt64Ty(context)),
            llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 0)));
        create_if_else(desc_is_null, [&]() {
            llvm::Value* new_desc = arr_api->allocate_descriptor_on_heap(desc_type);
            if (ASRUtils::is_character(*array_type)) {
                llvm::Type* str_desc_type = get_type_from_ttype_t_util(
                    expr, ASRUtils::extract_type(array_type), module);
                llvm::Value* str_desc = allocate_string_descriptor_on_heap(str_desc_type);
                builder->CreateStore(str_desc, arr_api->get_pointer_to_data(desc_type, new_desc));
            } else {
                llvm::Type* data_type = get_el_type(
                    expr, ASRUtils::extract_type(array_type), module);
                arr_api->reset_is_allocated_flag(desc_type, new_desc, data_type);
            }
            builder->CreateStore(new_desc, desc_ptr);
        }, [](){});
        return CreateLoad2(desc_type->getPointerTo(), desc_ptr);
    }


    llvm::Value *LLVMUtils::CreateLoad2([[maybe_unused]] llvm::Type *t, llvm::Value *x, bool is_volatile) {
#if defined(WITH_LFORTRAN_ASSERT) && LLVM_VERSION_MAJOR < 15
        if (t->isPointerTy() && x->getType()->isPointerTy() &&
                t->getPointerElementType()->isStructTy() &&
                x->getType()->getPointerElementType() == t->getPointerElementType() &&
                llvm::cast<llvm::StructType>(t->getPointerElementType())->getName().startswith("array.")) {
            LCOMPILERS_ASSERT_MSG(false,
                "CreateLoad2 loading array descriptor* from array descriptor* (expected **): " +
                LLVM::get_type_as_string(t));
        }
#endif
#if LLVM_VERSION_MAJOR >= 8
        if (llvm::MaybeAlign alignment = LLVM::known_underalignment(t, x,
                module->getDataLayout())) {
            return builder->CreateAlignedLoad(t, x, alignment, is_volatile);
        }
        return builder->CreateLoad(t, x, is_volatile);
#else
        // LLVM 7 has no `CreateLoad(Type*, Value*, bool)` and `CreateLoad(x)`
        // loads the pointee type of `x`. Callers rely on `t` being honored
        // (e.g. loading the data pointer through a descriptor pointer), as
        // it is by LLVM 8+, so cast the pointer to `t*` when they differ.
        if (t != x->getType()->getPointerElementType()) {
            x = builder->CreateBitCast(x, t->getPointerTo(
                x->getType()->getPointerAddressSpace()));
        }
        return builder->CreateLoad(x, is_volatile);
#endif
    }

    llvm::Value* LLVMUtils::CreateBitCastForStore(llvm::Value* value, [[maybe_unused]] llvm::Value* target_ptr) {
#if LLVM_VERSION_MAJOR < 15
        if (value->getType()->isPointerTy() && target_ptr->getType()->isPointerTy()) {
            llvm::Type* dest_pointee_type = target_ptr->getType()->getPointerElementType();
            if (value->getType() != dest_pointee_type) {
                value = builder->CreateBitCast(value, dest_pointee_type);
            }
        }
#endif
        return value;
    }

    /*
    TODO: To avoid the dyn_cast checks here, the alternative is to standardize
    llvm_symtab to always store the descriptor pointer value (not the slot) for
    descriptor arrays. Then get_array_descriptor_ptr could become a no-op.
    */
    llvm::Value* LLVMUtils::get_array_descriptor_ptr(llvm::Value* value,
            llvm::Type* arr_type,
            [[maybe_unused]] bool is_character_array) {
        llvm::Value* desc = value;
#if LLVM_VERSION_MAJOR < 15
        while (desc->getType()->isPointerTy() &&
               desc->getType()->getPointerElementType() != arr_type &&
               desc->getType()->getPointerElementType()->isPointerTy()) {
            llvm::Type* load_type = desc->getType()->getPointerElementType();
            if (load_type == desc->getType()) {
                break;
            }
            desc = CreateLoad2(load_type, desc);
        }
        if (desc->getType() != arr_type->getPointerTo()) {
            desc = builder->CreateBitCast(desc, arr_type->getPointerTo());
        }
#else
        if (auto *alloca_inst = llvm::dyn_cast<llvm::AllocaInst>(desc)) {
            llvm::Type* allocated_type = alloca_inst->getAllocatedType();
            if (allocated_type->isPointerTy()) {
                desc = CreateLoad2(arr_type->getPointerTo(), desc);
            }
        } else if (auto *global_var = llvm::dyn_cast<llvm::GlobalVariable>(desc)) {
            llvm::Type* value_type = global_var->getValueType();
            if (value_type->isPointerTy()) {
                desc = CreateLoad2(arr_type->getPointerTo(), desc);
            }
        }
        if (desc->getType()->isPointerTy()) {
            desc = builder->CreateBitCast(desc, arr_type->getPointerTo());
        }
#endif
        return desc;
    }

    llvm::Value* LLVMUtils::CreateGEP2(llvm::Type *t, llvm::Value *x,
            std::vector<llvm::Value *> &idx) {
#if defined(WITH_LFORTRAN_ASSERT) && LLVM_VERSION_MAJOR < 15
        // Validate that the type parameter matches the pointer's pointee type
        // Note: LLVM 15+ uses opaque pointers, so this check is not possible/needed
        LCOMPILERS_ASSERT(x->getType()->isPointerTy())
        llvm::Type* x_pointee_type = x->getType()->getPointerElementType();
        if (x_pointee_type != t) {
            std::string x_type_str = LLVM::get_type_as_string(x_pointee_type);
            std::string t_type_str = LLVM::get_type_as_string(t);
            LCOMPILERS_ASSERT_MSG(x_pointee_type == t,
                "CreateGEP2: Type mismatch - pointer pointee type (" +
                x_type_str + ") != type parameter (" +
                t_type_str + ")");
        }
#endif
        return builder->CreateGEP(t, x, idx);
    }

    llvm::Value* LLVMUtils::CreateGEP2(llvm::Type *type,
        llvm::Value *x, int idx) {
        // Validate struct access bounds
        if (type->isStructTy()) {
            [[maybe_unused]] unsigned num_elements = type->getStructNumElements();
            LCOMPILERS_ASSERT_MSG((unsigned)idx < num_elements,
                "CreateGEP2: Index " + std::to_string(idx) +
                " out of bounds for struct with " + std::to_string(num_elements) + " elements");
        }
        std::vector<llvm::Value*> idx_vec = {
        llvm::ConstantInt::get(context, llvm::APInt(32, 0)),
        llvm::ConstantInt::get(context, llvm::APInt(32, idx))};
        return LLVMUtils::CreateGEP2(type, x, idx_vec);
    }

    llvm::Value* LLVMUtils::CreateInBoundsGEP2(llvm::Type *t,
            llvm::Value *x, const std::vector<llvm::Value *> &idx) {
#if defined(WITH_LFORTRAN_ASSERT) && LLVM_VERSION_MAJOR < 15
        // Validate that the type parameter matches the pointer's pointee type
        // Note: LLVM 15+ uses opaque pointers, so this check is not possible/needed
        LCOMPILERS_ASSERT(x->getType()->isPointerTy())
        llvm::Type* x_pointee_type = x->getType()->getPointerElementType();
        if (x_pointee_type != t) {
            std::string x_type_str = LLVM::get_type_as_string(x_pointee_type);
            std::string t_type_str = LLVM::get_type_as_string(t);
            LCOMPILERS_ASSERT_MSG(x_pointee_type == t,
                "CreateInBoundsGEP2: Type mismatch - pointer pointee type (" +
                x_type_str + ") != type parameter (" +
                t_type_str + ")");
        }
#endif
        return builder->CreateInBoundsGEP(t, x, idx);
    }

    llvm::Function* LLVMUtils::_Deallocate() {
        std::string func_name = "_lfortran_free_alloc";
        llvm::Function *free_fn = LLVM::get_or_declare_function(*module, func_name,
                void_type, {
                    i8_ptr,
                    character_type
                });
        return free_fn;
    }

    llvm::Type* LLVMUtils::getIntType(int a_kind, bool get_pointer) {
        llvm::Type* type_ptr = nullptr;
        if( get_pointer ) {
            switch(a_kind)
            {
                case 1:
                    type_ptr = llvm::Type::getInt8Ty(context)->getPointerTo();
                    break;
                case 2:
                    type_ptr = llvm::Type::getInt16Ty(context)->getPointerTo();
                    break;
                case 4:
                    type_ptr = llvm::Type::getInt32Ty(context)->getPointerTo();
                    break;
                case 8:
                    type_ptr = llvm::Type::getInt64Ty(context)->getPointerTo();
                    break;
                case 16:
                    type_ptr = llvm::Type::getInt128Ty(context)->getPointerTo();
                    break;
                default:
                    LCOMPILERS_ASSERT(false);
            }
        } else {
            switch(a_kind)
            {
                case 1:
                    type_ptr = llvm::Type::getInt8Ty(context);
                    break;
                case 2:
                    type_ptr = llvm::Type::getInt16Ty(context);
                    break;
                case 4:
                    type_ptr = llvm::Type::getInt32Ty(context);
                    break;
                case 8:
                    type_ptr = llvm::Type::getInt64Ty(context);
                    break;
                case 16:
                    type_ptr = llvm::Type::getInt128Ty(context);
                    break;
                default:
                    LCOMPILERS_ASSERT(false);
            }
        }
        return type_ptr;
    }

    void LLVMUtils::start_new_block(llvm::BasicBlock *bb) {
        llvm::BasicBlock *last_bb = builder->GetInsertBlock();
        llvm::Function *fn = last_bb->getParent();
        llvm::Instruction *block_terminator = LLVM::get_terminator(last_bb);
        if (block_terminator == nullptr) {
            // The previous block is not terminated --- terminate it by jumping
            // to our new block
            builder->CreateBr(bb);
        }
        llvm_fn_insert_bb(fn, bb);
        builder->SetInsertPoint(bb);
    }

    void LLVMUtils::check_allocation(llvm::Value* ptr, llvm::Value* size,
            const std::function<void()>& on_failure) {
        llvm::Function* fn = builder->GetInsertBlock()->getParent();
        if (allocate_failure_bb == nullptr || allocate_failure_bb->getParent() != fn) {
            return;
        }
        llvm::Type* i64 = llvm::Type::getInt64Ty(context);
        size = builder->CreateSExtOrTrunc(size, i64);
        if (allocate_failure_size == nullptr) {
            allocate_failure_size = CreateAlloca(i64, nullptr, "allocate_failure_size");
        }
        builder->CreateStore(size, allocate_failure_size);
        llvm::Value* is_null = builder->CreateIsNull(ptr);
        llvm::Value* is_nonzero_size = builder->CreateICmpNE(
            size, llvm::ConstantInt::get(i64, 0));
        llvm::Value* failed = builder->CreateAnd(is_null, is_nonzero_size);
        llvm::BasicBlock* allocated_bb = llvm::BasicBlock::Create(context, "allocate.ok", fn);
        llvm::BasicBlock* failed_bb = allocate_failure_bb;
        if (on_failure) {
            failed_bb = llvm::BasicBlock::Create(context, "allocate.undo", fn);
        }
        llvm::MDNode* unlikely = llvm::MDBuilder(context).createBranchWeights(1, 1 << 20);
        builder->CreateCondBr(failed, failed_bb, allocated_bb, unlikely);
        if (on_failure) {
            builder->SetInsertPoint(failed_bb);
            on_failure();
            builder->CreateBr(allocate_failure_bb);
        }
        builder->SetInsertPoint(allocated_bb);
    }

    llvm::Value* LLVMUtils::lfortran_str_cmp(llvm::Value* left_arg, llvm::Value* right_arg,
                                             std::string runtime_func_name, llvm::Module& module)
    {
        llvm::Type* character_type = llvm::Type::getInt8Ty(context)->getPointerTo();
        llvm::Function *fn = LLVM::get_or_declare_function(module, runtime_func_name,
                i1, {
                    character_type->getPointerTo(),
                    character_type->getPointerTo()
                });
        llvm::AllocaInst *pleft_arg = LLVMUtils::CreateAlloca(character_type);
        LLVM::CreateStore(*builder, left_arg, pleft_arg);
        llvm::AllocaInst *pright_arg = LLVMUtils::CreateAlloca(character_type);
        LLVM::CreateStore(*builder, right_arg, pright_arg);
        std::vector<llvm::Value*> args = {pleft_arg, pright_arg};
        return builder->CreateCall(fn, args);
    }

    bool LLVMUtils::is_proper_array_of_strings_llvm_var([[maybe_unused]]ASR::ttype_t* type, [[maybe_unused]] llvm::Value* str){
        LCOMPILERS_ASSERT(ASRUtils::is_array(type))
        LCOMPILERS_ASSERT(ASRUtils::is_character(*type))
        // std::cout<<str->getType()->isPointerTy() << " "
        //                     << !str->getType()->getPointerElementType()->isPointerTy() << " "
        //                     << (str->getType() == get_type_from_ttype_t_util(type, module)) << " "
        //                     << (str->getType()->getPointerElementType()->getContainedType(0) == string_descriptor->getPointerTo()) << " ";
#if LLVM_VERSION_MAJOR < 15
        ASR::String_t* str_type = ASRUtils::get_string_type(type);
        switch(ASRUtils::extract_physical_type(type)){
            case ASR::DescriptorArray:
            case ASR::AssumedRankArray:{
                switch (str_type->m_physical_type){
                    // A pointer to the Array Descriptor => `{ %string_descriptor*, i32, %dimension_descriptor*, i1, i32 }`
                    case ASR::DescriptorString:{
                        return str->getType()->isPointerTy() &&
                            !str->getType()->getPointerElementType()->isPointerTy() &&
                            (str->getType()->getPointerElementType()->getContainedType(0) == string_descriptor->getPointerTo());
                    }
                    case ASR::CChar:{
                        throw LCompilersException("DescriptorArray can't exist with CChar string physical type");
                    }
                    default:
                        throw LCompilersException("Unhandled String Physical type");
                }
            }
            case ASR::UnboundedPointerArray:
            case ASR::PointerArray:
            case ASR::StringArraySinglePointer:{
                switch (str_type->m_physical_type){
                    // `string_descriptor*` and `char*`
                    case ASR::DescriptorString :
                    case ASR::CChar : {
                        return str->getType()->isPointerTy() &&
                            !str->getType()->getPointerElementType()->isPointerTy() &&
                            (str->getType()->getPointerElementType() == get_StringType(type));
                    }
                    default:
                        throw LCompilersException("Unhandled String Physical type");
                }

            }
            default:
                throw LCompilersException ("Unhandled Array Physical type");
        }
#else
    // Can't check so return true
    return true;
#endif
    }



    bool LLVMUtils::is_proper_string_llvm_variable([[maybe_unused]]ASR::String_t* str_type, [[maybe_unused]]llvm::Value* str){
#if LLVM_VERSION_MAJOR < 15
        switch (str_type->m_physical_type){
            case ASR::DescriptorString:
            case ASR::CChar: { // Check for => `string_descriptor*` and `char*`
                return str->getType()->isPointerTy() &&
                    !str->getType()->getPointerElementType()->isPointerTy() &&
                    (get_StringType((ASR::ttype_t*)str_type)->getPointerTo() == str->getType()) &&
                    (str->getType()->getPointerElementType() == get_StringType((ASR::ttype_t*)str_type));
            }
            default:
            throw LCompilersException("Unhandled string physical type");
        }
#else
        // Can't check so return true
        return true;
#endif
    }

    void LLVMUtils::set_string_memory_on_heap(ASR::string_physical_typeType str_physical_type,
        llvm::Value* str , llvm::Value* len, int64_t char_kind){

        /* Fetch String Data Based On PhysicalType */
        llvm::Value *str_data {};
        switch (str_physical_type) {
            case ASR::DescriptorString: {
                str_data = CreateGEP2(string_descriptor, str, 0);
                break;
            }
            default:
                throw LCompilersException("Unhandled string physical type");
        }

        /* Call Proper `malloc` Depending On Length  */
        llvm::Value* mem_allocated {};
        if( llvm::isa<llvm::Constant>(len) ){ 
            /*
                --> Handle CompileTime Length <--
                * Max(length, 1)
                * Call `malloc` directly
            */
            const int64_t compileTime_len = llvm::dyn_cast<llvm::ConstantInt>(len)->getValue().getSExtValue();
            if(compileTime_len < 0) {throw LCompilersException("String length cannot be negative.");}
            llvm::Value *mem_to_allocate = llvm::ConstantInt::get(context,
                    llvm::APInt(64, std::max(compileTime_len, (int64_t) 1) * char_kind));
            mem_allocated = LLVM::lfortran_malloc(context, *module, *builder, mem_to_allocate);
            check_allocation(mem_allocated, mem_to_allocate);
        } else {
            /*
                --> Handle RunTime Length <--
                * Call `_lfortran_string_malloc`. It handles proper length at runtime.
            */
            len = convert_kind(len, llvm::Type::getInt64Ty(context));
            if (char_kind > 1) {
                len = builder->CreateMul(len, llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), char_kind));
            }
            mem_allocated = LLVM::lfortran_string_malloc(context, *module, *builder, len);
            check_allocation(mem_allocated, len);
        }

        /* Store Allocated Memory */
        builder->CreateStore(mem_allocated, str_data);
    }
    void LLVMUtils::set_string_memory_on_stack(ASR::string_physical_typeType str_physical_type,
        llvm::Value* str, llvm::Value* len, int char_kind){

        llvm::Value* str_len{}, *str_data{};
        if(str_physical_type == ASR::DescriptorString){
            str_data = CreateGEP2(string_descriptor, str, 0);
            str_len = CreateGEP2(string_descriptor, str, 1);
        } else {
            throw LCompilersException("Unhandled string physical type");
        }
        llvm::Value *mem_to_allocate = builder->CreateSExtOrTrunc(len, llvm::Type::getInt32Ty(context));
        if (char_kind > 1) {
            mem_to_allocate = builder->CreateMul(mem_to_allocate, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), char_kind));
        }
        llvm::Value *s_alloc = builder->CreateAlloca(llvm::Type::getInt8Ty(context), mem_to_allocate);
        builder->CreateStore(s_alloc, str_data);
        builder->CreateStore(convert_kind(len, llvm::Type::getInt64Ty(context)), str_len);
    }


    llvm::Value* LLVMUtils::create_string(ASR::String_t* str, std::string name){
        switch(str->m_physical_type){
            case (ASR::DescriptorString):{
                return create_string_descriptor(name);
                break;
            }
            default:
                throw LCompilersException("Unhandled string physical type");
        }
    }

    llvm::Value* LLVMUtils::create_empty_string_descriptor(std::string name){
        return create_string_descriptor(
            llvm::ConstantPointerNull::getNullValue(character_type),
            llvm::ConstantInt::get(context, llvm::APInt(64, 0)),
            name);
    }

    llvm::Value* LLVMUtils::create_string_descriptor(llvm::Value* data, llvm::Value* len, std::string name){
        llvm::Value* str_desc = create_string_descriptor(name);
        builder->CreateStore(data, CreateGEP2(string_descriptor, str_desc, 0));
        builder->CreateStore(len, CreateGEP2(string_descriptor, str_desc, 1));
        return str_desc;
    }

    void LLVMUtils::clone_string_state(llvm::Value* const dest, llvm::Value* const src, ASR::String_t* const string_type){
        LCOMPILERS_ASSERT(is_proper_string_llvm_variable(string_type, dest));
        LCOMPILERS_ASSERT(is_proper_string_llvm_variable(string_type, src));
        llvm::Value* const src_len = get_string_length(string_type, src);
        llvm::Value* const dest_len = get_string_length(string_type, dest, true);

        builder->CreateStore(src_len, dest_len);
        set_string_memory_on_heap(string_type->m_physical_type, dest, src_len, string_type->m_kind);
    }

    bool LLVMUtils::is_string_length_setable(ASR::String_t* string_t){
        switch(string_t->m_physical_type){
            case ASR::DescriptorString:{
                return true;
            }
            case ASR::CChar:{
                return false;
            }
            default:
                throw LCompilersException("Unhandled string physical type");
        }
    }
    llvm::Value* LLVMUtils::create_stringView(ASR::String_t* string_t, llvm::Value* data, llvm::Value* len, std::string name){
        /* Assertions */
        LCOMPILERS_ASSERT(!len->getType()->isPointerTy())
        LCOMPILERS_ASSERT(len->getType()->isIntegerTy(64))
        LCOMPILERS_ASSERT(data->getType() == character_type)

        /* Create String Based On PhsyicalType */
        llvm::Value* string = create_string(string_t, name);

        /* Store Data */
        builder->CreateStore(data, get_string_data(string_t, string, true));

        /* Store Length */
        if(is_string_length_setable(string_t)){
            builder->CreateStore(len, get_string_length(string_t, string, true));
        }

        return string;
    }

    llvm::Value* LLVMUtils::create_string_descriptor(std::string name){
        return CreateAlloca(string_descriptor, nullptr, name);
    }

    llvm::Value* LLVMUtils::get_string_data(ASR::String_t* str_type, llvm::Value* str, bool get_pointer_to_data){
        LCOMPILERS_ASSERT(is_proper_string_llvm_variable(str_type, str))
        llvm::Value* ptr_to_data {};
        switch (str_type->m_physical_type)
        {
            case ASR::DescriptorString:{
                ptr_to_data = create_gep2(string_descriptor, str, 0);
                break;
            }
            case ASR::CChar:{
                if (!get_pointer_to_data) return str;
                llvm::Value* char_ptr = CreateAlloca(character_type, nullptr, "cchar_ptr");
                builder->CreateStore(str, char_ptr);
                ptr_to_data = char_ptr;
                break;
            }
            default:
                throw LCompilersException("Unsupported string physical type.");
        }
        if(get_pointer_to_data) {
            return ptr_to_data;
        } else {
            return builder->CreateLoad(
                character_type, ptr_to_data);
        }
    }
    // >>>>>>>>>>>>>> Refactor this

    llvm::Value* LLVMUtils::get_string_length(ASR::String_t* str_type, llvm::Value* str, bool get_pointer_to_len){
        LCOMPILERS_ASSERT(is_proper_string_llvm_variable(str_type, str))
        if(!get_pointer_to_len && str_type->m_len && ASRUtils::is_value_constant(str_type->m_len)){ // CompileTime-Constant Length
            int64_t len; ASRUtils::extract_value(str_type->m_len, len);
            llvm::Value* len_tmp = llvm::ConstantInt::get(context, llvm::APInt(64, len));
                return len_tmp;
        } else {
            switch (str_type->m_physical_type)
            {
                case ASR::DescriptorString:{
                    llvm::Value* ptr_to_len = create_gep2(string_descriptor, str, 1);
                    if(get_pointer_to_len){
                        return ptr_to_len;
                    } else {
                        return builder->CreateLoad(llvm::Type::getInt64Ty(context), ptr_to_len);
                    }
                }
                case ASR::CChar:{
                    // return llvm::ConstantInt::get(context, llvm::APInt(64, 1));
                    throw LCompilersException("Length of string physical CChar, should be a compile-time constant(atleast for now)");
                }
                default:
                    throw LCompilersException("Unsupported string physical type.");
            }
        }
    }

    std::pair<llvm::Value*, llvm::Value*> LLVMUtils::get_string_length_data(ASR::String_t* str_type, llvm::Value* str,
        bool get_pointer_to_data, bool get_pointer_to_len){
        llvm::Value* data = get_string_data(str_type, str, get_pointer_to_data);
        llvm::Value* len = get_string_length(str_type, str, get_pointer_to_len);
        return std::make_pair(data, len);
    }



    // TODO : Refactor names of the following two functions.

    llvm::Value* LLVMUtils::get_string_element_in_array_(ASR::String_t* str_type, llvm::Value* data, llvm::Value* arr_idx){

        llvm::Value* string_len = get_string_length(str_type, data);
        llvm::Value* string_data = get_string_data(str_type, data);
        // The offset does not overflow. Without `nsw`, LLVM may fold the offset
        // zero into a GEP whose index wraps around, and LLVM 11 then takes
        // that address for one outside of a numeric object.
        llvm::Value* actual_idx = builder->CreateNSWMul(convert_kind(arr_idx, llvm::Type::getInt64Ty(context)), string_len);
        int kind = checked_integer_cast<int>(str_type->m_kind);
        if (kind > 1) {
            llvm::Value* kind_val = llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), kind);
            actual_idx = builder->CreateNSWMul(actual_idx, kind_val);
        }
        llvm::Value* desired_element =  builder->CreateGEP(llvm::Type::getInt8Ty(context), string_data, actual_idx);
        return desired_element;
    }

    llvm::Value* LLVMUtils::get_string_element_in_array(ASR::String_t* str_type, llvm::Value* data, llvm::Value* arr_idx){
        llvm::Value* desired_ptr = get_string_element_in_array_(str_type, data, arr_idx);
        return create_string_descriptor(desired_ptr, get_string_length(str_type, data), "arr_element");
    }

    llvm::Value* LLVMUtils::get_inline_string_element(ASR::String_t* str_type,
            llvm::Value* blob_ptr, llvm::Value* idx, std::string name){
        int64_t len = 1;
        if (str_type->m_len) {
            ASRUtils::extract_value(str_type->m_len, len);
        }
        llvm::Value* elem_bytes = llvm::ConstantInt::get(
            llvm::Type::getInt64Ty(context), len * str_type->m_kind);
        llvm::Value* off = builder->CreateMul(
            convert_kind(idx, llvm::Type::getInt64Ty(context)), elem_bytes);
        // blob_ptr points at the inline [count*len x i8] blob; view it as a
        // flat i8 buffer before indexing to the element.
        llvm::Value* bytes = builder->CreateBitCast(blob_ptr, character_type);
        llvm::Value* elem_ptr = create_ptr_gep2(
            llvm::Type::getInt8Ty(context), bytes, off);
        return create_string_descriptor(elem_ptr,
            llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), len), name);
    }


    void LLVMUtils::allocate_allocatable_string(ASR::String_t* str_type, llvm::Value* str, llvm::Value* amount_to_allocate,
            bool check_allocated){
        if (check_allocated) {
            // Make sure the str data was not allocated before (equals null)
            llvm::Value* str_data = get_string_data(str_type, str);
            llvm::Value* null_ptr = llvm::ConstantPointerNull::get(static_cast<llvm::PointerType*>(str_data->getType()));

            llvm::Value* is_not_null = builder->CreateICmpNE(str_data, null_ptr);

            create_if_else(is_not_null, [&]() {
                llvm::Value *fmt_ptr {};
                {
                    static const std::string GLOBAL_ERROR_ID = "__Wrong_allocation";
                    fmt_ptr = module->getNamedGlobal(GLOBAL_ERROR_ID);
                    if(!fmt_ptr){fmt_ptr = builder->CreateGlobalString("Attempting to allocate already allocated variable!", GLOBAL_ERROR_ID);}
                    fmt_ptr = builder->CreateBitCast(fmt_ptr, llvm::Type::getInt8Ty(context)->getPointerTo());
                }
                // TODO: Use new llvm_utils->generate_runtime_error api here
                print_error(context, *module, *builder, {fmt_ptr});
                emit_error_exit();
            }, [&]() {
                // value is null so do nothing
            });
        }

        switch (str_type->m_len_kind){
            case ASR::ExpressionLength:
            case ASR::AssumedLength:{ //String length remains the same
                set_string_memory_on_heap(str_type->m_physical_type,
                    str, get_string_length(str_type, str), str_type->m_kind);
                break;
            }
            case ASR::DeferredLength:{
                LCOMPILERS_ASSERT(amount_to_allocate)
                set_string_memory_on_heap(str_type->m_physical_type, str, amount_to_allocate, str_type->m_kind);
                llvm::Value* str_len = get_string_length(str_type, str, true); // Pointer to it (e.g `i64*`)
                builder->CreateStore(
                    convert_kind(amount_to_allocate, llvm::Type::getInt64Ty(context)),
                    str_len);
                break;
            }
            default:
                throw LCompilersException("Unhandled string length kind");
        }
    }

    void LLVMUtils::allocate_allocatable_array_of_strings(ASR::String_t* str_type, llvm::Value* str,
        llvm::Value* string_length_to_allocate, llvm::Value* array_size_to_allocte, bool realloc){

        switch (str_type->m_len_kind){
            case ASR::ExpressionLength:
            case ASR::AssumedLength:{
                llvm::Value* len_to_use;
                if (string_length_to_allocate) {
                    len_to_use = convert_kind(
                        string_length_to_allocate,
                        llvm::Type::getInt64Ty(context));
                    builder->CreateStore(len_to_use, get_string_length(str_type, str, true));
                } else {
                    len_to_use = get_string_length(str_type, str);
                }
                set_array_of_strings_memory_on_heap(
                    str_type,
                    str,
                    len_to_use,
                    array_size_to_allocte,
                    realloc);
                break;
            }
            case ASR::DeferredLength:{ // Set memory + Length
                LCOMPILERS_ASSERT(string_length_to_allocate)
                string_length_to_allocate =
                    convert_kind(
                        string_length_to_allocate,
                        llvm::Type::getInt64Ty(context));
                set_array_of_strings_memory_on_heap(
                    str_type,
                    str,
                    string_length_to_allocate,
                    array_size_to_allocte,
                    realloc);
                builder->CreateStore(string_length_to_allocate, get_string_length(str_type, str, true));
                break;
            }
            default:
                throw LCompilersException("Unhandled string length kind");
        }
    }
    llvm::Value* LLVMUtils::get_stringArray_whole_size(ASR::ttype_t* type){
        LCOMPILERS_ASSERT(ASRUtils::is_array_of_strings(type))
        ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(ASRUtils::type_get_past_allocatable_pointer(type));
        ASR::String_t* str = ASRUtils::get_string_type(arr->m_type);

        int64_t str_len = 0;
        if(ASRUtils::extract_int64_from_constant(str->m_len, str_len) && ASRUtils::is_fixed_size_array(type)){
            int64_t arr_size = ASRUtils::get_fixed_size_of_array(type);
            return llvm::ConstantInt::get(
                context, llvm::APInt(64, arr_size * str_len * str->m_kind));
        } else {
            LCOMPILERS_ASSERT_MSG(false, "Not Implemented case : Array size and string length should be compile time constants");
        }
        return nullptr;

    }
    void LLVMUtils::set_array_of_strings_memory_on_heap(
        ASR::String_t* str_type,
        llvm::Value* str, 
        llvm::Value* string_len_to_allocate,
        llvm::Value* array_size_to_allocate,
        bool realloc){
        // Calculate needed memory (array_size * string_length)
        llvm::Value* whole_memory_needed = builder->CreateMul(
            convert_kind(array_size_to_allocate, llvm::Type::getInt64Ty(context)),
            convert_kind(string_len_to_allocate, llvm::Type::getInt64Ty(context)));

        int char_kind = checked_integer_cast<int>(str_type->m_kind);
        if (char_kind > 1) {
            whole_memory_needed = builder->CreateMul(whole_memory_needed,
                llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), char_kind));
        }

        // Allocate memory and store in string's data ptr.
        llvm::Value* allocated_mem = realloc ?
            LLVMArrUtils::lfortran_realloc(context, *module, *builder, get_string_data(str_type, str), whole_memory_needed)
            : LLVMArrUtils::lfortran_malloc(context, *module, *builder, whole_memory_needed);
        check_allocation(allocated_mem, whole_memory_needed);
        builder->CreateStore(allocated_mem, get_string_data(str_type, str, true));
    }

    void LLVMUtils::set_array_of_strings_memory_on_stack(ASR::String_t* str_type,llvm::Value* str,
        llvm::Value* str_len, llvm::Value* array_size){

        llvm::Value* whole_memory_needed = builder->CreateMul(
            convert_kind(array_size, llvm::Type::getInt64Ty(context)),
            convert_kind(str_len   , llvm::Type::getInt64Ty(context)));

        int char_kind = checked_integer_cast<int>(str_type->m_kind);
        if (char_kind > 1) {
            whole_memory_needed = builder->CreateMul(whole_memory_needed,
                llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), char_kind));
        }

        llvm::Value* allocated_mem{};
        allocated_mem = builder->CreateAlloca(llvm::Type::getInt8Ty(context), whole_memory_needed);
        builder->CreateStore(allocated_mem, get_string_data(str_type, str, true));
    }


    llvm::Value* LLVMUtils::get_stringArray_data(ASR::ttype_t* type, llvm::Value* arr_ptr, bool get_pointer_to_data /*default*/){
        LCOMPILERS_ASSERT(is_proper_array_of_strings_llvm_var(type, arr_ptr))
        LCOMPILERS_ASSERT(ASRUtils::is_array_of_strings(type))
        ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(ASRUtils::type_get_past_allocatable_pointer(type));
        ASR::String_t* str = ASRUtils::get_string_type(arr->m_type);
        switch(arr->m_physical_type){
            case ASR::DescriptorArray:
            case ASR::AssumedRankArray: {
                llvm::Type* type_ = get_type_from_ttype_t_util(nullptr, ASRUtils::type_get_past_allocatable_pointer(type), module);
                llvm::Value* str_desc = builder->CreateLoad(
                    get_StringType(ASRUtils::extract_type(type))->getPointerTo(),
                    arr_api->get_pointer_to_data(type_, arr_ptr));
                return get_string_data(str, str_desc, get_pointer_to_data);
            }
            case ASR::UnboundedPointerArray:
            case ASR::PointerArray:
            case ASR::StringArraySinglePointer:{
                return get_string_data(str, arr_ptr, get_pointer_to_data);
            }
            default:
                throw LCompilersException("Unhandled Array Physical Type");
        }
    }
    llvm::Value* LLVMUtils::get_stringArray_length(ASR::ttype_t* type, llvm::Value* arr_ptr){
        LCOMPILERS_ASSERT(is_proper_array_of_strings_llvm_var(type, arr_ptr))
        LCOMPILERS_ASSERT(ASRUtils::is_array_of_strings(type))
        ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(ASRUtils::type_get_past_allocatable_pointer(type));
        ASR::String_t* str = ASRUtils::get_string_type(arr->m_type);
        switch(arr->m_physical_type){
            case ASR::DescriptorArray:
            case ASR::AssumedRankArray: {
                llvm::Type* type_ = get_type_from_ttype_t_util(nullptr, ASRUtils::type_get_past_allocatable_pointer(type), module);
                llvm::Value* str_desc = builder->CreateLoad(
                    get_StringType(ASRUtils::extract_type(type))->getPointerTo(),
                    arr_api->get_pointer_to_data(type_, arr_ptr));
                return get_string_length(str, str_desc);
            }
            case ASR::UnboundedPointerArray:
            case ASR::PointerArray:
            case ASR::StringArraySinglePointer:{
                return get_string_length(str, arr_ptr);
            }
            default:
                throw LCompilersException("Unhandled Array Physical Type");
        }
    }

    void LLVMUtils::free_strings(ASR::expr_t* expr,
        llvm::Value* tmp /*ptr to Array of strings OR standalone string*/){
        ASR::ttype_t* type = ASRUtils::expr_type(expr);
        LCOMPILERS_ASSERT(ASRUtils::is_character(*type))

        ASR::String_t* str_type = ASRUtils::get_string_type(type);
        if (ASRUtils::is_string_only(type) &&
                str_type->m_physical_type == ASR::CChar) {
            llvm::Value* data_ptr = builder->CreateLoad(character_type, tmp);
            builder->CreateCall(_Deallocate(), {get_allocator(module), data_ptr});
            builder->CreateStore(
                llvm::ConstantPointerNull::getNullValue(character_type), tmp);
            return;
        }

        // Get string representation in the backend (e.g. `i8*` or `string_descriptor*`)
        llvm::Value* str{};
        if (ASRUtils::is_string_only(type)) {
           str = tmp;
        } else if (ASRUtils::is_array_of_strings(type)){
            llvm::Value* array_of_strings = tmp;
            switch(ASRUtils::extract_physical_type(type)) {
                case ASR::DescriptorArray:
                case ASR::AssumedRankArray:
                    str = builder->CreateLoad(
                        get_StringType(ASRUtils::extract_type(type))->getPointerTo(),
                        arr_api->get_pointer_to_data(expr, type, array_of_strings, module));
                    break;
                case ASR::PointerArray:
                    str = array_of_strings;
                    break;
                default:
                    throw LCompilersException("Unhandled array of strings type");
            }
        } else {
            throw LCompilersException("Unvalid state");
        }
        LCOMPILERS_ASSERT(str)
        llvm::Value* str_data {}, *str_len {};
        std::tie(str_data, str_len) = get_string_length_data(str_type, str, true, true);
        builder->CreateCall(_Deallocate(),{get_allocator(module), builder->CreateLoad(character_type, str_data)});
        builder->CreateStore(llvm::ConstantPointerNull::getNullValue(character_type), str_data);

        if (str_type->m_len_kind == ASR::string_length_kindType::DeferredLength) {
            builder->CreateStore(llvm::ConstantInt::get(llvm::Type::getInt64Ty(context),0), str_len);
        }
    }


    llvm::Value* LLVMUtils::lfortran_str_copy(
        llvm::Value* dest, llvm::Value *src,
        ASR::String_t* dest_str_type, ASR::String_t* src_str_type,
        bool is_dest_allocatable, bool dest_always_nonnull) {
        llvm::Value *lhs_data, *lhs_len;
        llvm::Value *rhs_data, *rhs_len;

        if (dest_str_type->m_physical_type == ASR::CChar) {
            lhs_data = dest;
            lhs_len = builder->CreateAlloca(
                llvm::Type::getInt64Ty(context), nullptr, "cchar_len");
            builder->CreateStore(
                llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), 0),
                lhs_len);
        } else {
            std::tie(lhs_data, lhs_len) = get_string_length_data(
                dest_str_type, dest, true, true);
        }

        if (src_str_type->m_physical_type == ASR::CChar) {
            rhs_data = src;
            rhs_len = get_string_length(src_str_type, src);
        } else {
            std::tie(rhs_data, rhs_len) = get_string_length_data(
                src_str_type, src);
        }

        // For struct members (like common blocks) with fixed-length CHARACTER,
        // the descriptor may be initialized with zeroinitializer (length=0).
        // If we know the declared length at compile time, store it in the
        // descriptor before calling strcpy so the runtime allocates the right size.
        if (is_dest_allocatable && dest_str_type->m_len &&
            ASRUtils::is_value_constant(dest_str_type->m_len)) {
            int64_t declared_len = 0;
            ASRUtils::extract_value(dest_str_type->m_len, declared_len);
            if (declared_len > 0) {
                llvm::Value* len_const = llvm::ConstantInt::get(
                    llvm::Type::getInt64Ty(context), declared_len);
                builder->CreateStore(len_const, lhs_len);
            }
        }

        int kind = checked_integer_cast<int>(dest_str_type->m_kind);
        llvm::Value* char_kind = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), kind);

        return lfortran_str_copy_with_data(lhs_data, lhs_len, rhs_data, rhs_len,
                                           dest_str_type->m_len_kind == ASR::string_length_kindType::DeferredLength,
                                           is_dest_allocatable, char_kind, dest_always_nonnull);
    }

    void LLVMUtils::copy_fixed_size_array_of_strings(
        llvm::Value* dest, llvm::Value* src,
        ASR::ttype_t* dest_type, ASR::ttype_t* src_type) {
        LCOMPILERS_ASSERT(ASRUtils::is_array_of_strings(src_type));
        if (!(ASRUtils::extract_physical_type(src_type) == ASR::PointerArray &&
                ASRUtils::extract_physical_type(dest_type) == ASR::PointerArray &&
                ASRUtils::is_fixed_size_array(src_type))) {
            throw CodeGenError("Copying this kind of character array is not implemented yet");
        }
        ASR::String_t* dest_str_type = ASRUtils::get_string_type(dest_type);
        ASR::String_t* src_str_type = ASRUtils::get_string_type(src_type);

        llvm::Value* src_data = get_string_data(src_str_type, src);
        llvm::Value* src_len = get_string_length(src_str_type, src);
        llvm::Value* total_bytes = builder->CreateMul(src_len,
            llvm::ConstantInt::get(i64, ASRUtils::get_fixed_size_of_array(src_type)
                * src_str_type->m_kind));
        // The destination buffer is normally allocated together with its
        // struct (see `allocate_array_members_of_struct`). Elements of class
        // arrays are an exception: `struct_deepcopy` (class array components)
        // and `reshape` of a class array create them as zero-filled memory
        // and fill them through the vtable `_copy_<T>` function, as their
        // dynamic type is only known at runtime. Their buffer is still NULL
        // here, so allocate it.
        llvm::Value* dest_data_ptr = get_string_data(dest_str_type, dest, true);
        llvm::Value* dest_is_null = builder->CreateICmpEQ(
            CreateLoad2(character_type, dest_data_ptr),
            llvm::ConstantPointerNull::get(character_type));
        create_if_else(dest_is_null, [&]() {
            builder->CreateStore(LLVMArrUtils::lfortran_malloc(
                context, *module, *builder, total_bytes), dest_data_ptr);
        }, [](){});
        llvm::Value* dest_data = CreateLoad2(character_type, dest_data_ptr);
        // `memmove`, as `s = s` passes the same storage for src and dest.
        builder->CreateMemMove(dest_data, llvm::MaybeAlign(),
            src_data, llvm::MaybeAlign(), total_bytes);
        builder->CreateStore(src_len,
            get_string_length(dest_str_type, dest, true));
    }

    llvm::Value* LLVMUtils::lfortran_str_copy_with_data(
        llvm::Value *lhs_data, llvm::Value *lhs_len,
        llvm::Value *rhs_data, llvm::Value *rhs_len,
        bool is_dest_deferred, bool is_dest_allocatable, llvm::Value *char_kind,
        bool dest_always_nonnull) {
        llvm::Value* is_lhs_deferred = llvm::ConstantInt::get(context, llvm::APInt(8, is_dest_deferred));
        llvm::Value* is_lhs_allocatable= llvm::ConstantInt::get(context, llvm::APInt(8, is_dest_allocatable));

        if (char_kind == nullptr) {
            char_kind = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 1);
        }

        auto emit_strcpy_alloc_call = [&]() -> llvm::Value* {
            std::string runtime_func_name = "_lfortran_strcpy_alloc";
            llvm::Function *fn = LLVM::get_or_declare_function(*module, runtime_func_name,
                    void_type,
                    {
                        i8_ptr,
                        i8_ptr->getPointerTo(),
                        i64->getPointerTo(),
                        i8, i8,
                        i8_ptr,
                        i64, i32
                    });
            fn->addParamAttr(1, llvm::Attribute::NoCapture);
            fn->addParamAttr(2, llvm::Attribute::NoCapture);
            fn->addParamAttr(5, llvm::Attribute::NoCapture);
            llvm::Value* allocator = get_allocator(module);
            return builder->CreateCall(fn, {
                allocator,
                lhs_data, lhs_len,
                is_lhs_allocatable, is_lhs_deferred,
                rhs_data, rhs_len, char_kind});
        };

        if (!is_dest_deferred && !is_dest_allocatable) {
            if (auto* ck_const = llvm::dyn_cast<llvm::ConstantInt>(char_kind);
                ck_const && ck_const->getZExtValue() == 1) {
                llvm::Value* dest_ptr = CreateLoad2(i8_ptr, lhs_data);
                auto emit_inline_copy = [&]() {
                    llvm::Value* dest_len = CreateLoad2(i64, lhs_len);
                    llvm::Value* zero = llvm::ConstantInt::get(i64, 0);
                    llvm::Value* rhs_pos = builder->CreateICmpSGT(rhs_len, zero);
                    llvm::Value* rhs_clamped = builder->CreateSelect(rhs_pos, rhs_len, zero);
                    llvm::Value* copy_lt = builder->CreateICmpSLT(rhs_clamped, dest_len);
                    llvm::Value* copy_len = builder->CreateSelect(copy_lt, rhs_clamped, dest_len);
                    llvm::Value* has_copy = builder->CreateICmpSGT(copy_len, zero);
                    create_if_else(has_copy, [&]() {
                        builder->CreateMemMove(dest_ptr, llvm::MaybeAlign(1),
                            rhs_data, llvm::MaybeAlign(1), copy_len);
                    }, [](){});
                    llvm::Value* pad_len = builder->CreateSub(dest_len, copy_len);
                    llvm::Value* has_pad = builder->CreateICmpSGT(pad_len, zero);
                    create_if_else(has_pad, [&]() {
                        llvm::Value* pad_ptr = create_ptr_gep2(i8, dest_ptr, copy_len);
                        builder->CreateMemSet(pad_ptr,
                            llvm::ConstantInt::get(i8, ' '), pad_len, llvm::MaybeAlign(1));
                    }, [](){});
                };
                if (dest_always_nonnull) {
                    emit_inline_copy();
                    return nullptr;
                }
                llvm::Value* dest_is_nonnull = builder->CreateICmpNE(
                    dest_ptr, llvm::ConstantPointerNull::get(i8_ptr));
                create_if_else(dest_is_nonnull, emit_inline_copy, [&]() {
                    if (auto* call = llvm::dyn_cast<llvm::CallInst>(
                            emit_strcpy_alloc_call())) {
#if LLVM_VERSION_MAJOR >= 14
                        call->addFnAttr(llvm::Attribute::Cold);
#else
                        call->addAttribute(llvm::AttributeList::FunctionIndex,
                            llvm::Attribute::Cold);
#endif
                    }
                });
                return nullptr;
            }
        }

        if (is_dest_deferred && is_dest_allocatable) {
            if (auto* ck_const = llvm::dyn_cast<llvm::ConstantInt>(char_kind);
                ck_const && ck_const->getZExtValue() == 1) {
                llvm::Value* dest_ptr = CreateLoad2(i8_ptr, lhs_data);
                llvm::Value* dest_len = CreateLoad2(i64, lhs_len);
                llvm::Value* dest_is_nonnull = builder->CreateICmpNE(
                    dest_ptr, llvm::ConstantPointerNull::get(i8_ptr));
                llvm::Value* same_len = builder->CreateICmpEQ(dest_len, rhs_len);
                llvm::Value* can_reuse = builder->CreateAnd(dest_is_nonnull, same_len);
                create_if_else(can_reuse, [&]() {
                    llvm::Value* zero = llvm::ConstantInt::get(i64, 0);
                    llvm::Value* has_copy = builder->CreateICmpSGT(rhs_len, zero);
                    create_if_else(has_copy, [&]() {
                        builder->CreateMemMove(dest_ptr, llvm::MaybeAlign(1),
                            rhs_data, llvm::MaybeAlign(1), rhs_len);
                    }, [](){});
                }, [&]() {
                    if (auto* call = llvm::dyn_cast<llvm::CallInst>(
                            emit_strcpy_alloc_call())) {
#if LLVM_VERSION_MAJOR >= 14
                        call->addFnAttr(llvm::Attribute::Cold);
#else
                        call->addAttribute(llvm::AttributeList::FunctionIndex,
                            llvm::Attribute::Cold);
#endif
                    }
                    builder->CreateStore(rhs_len, lhs_len);
                });
                return nullptr;
            }
        }

        return emit_strcpy_alloc_call();
    }

    llvm::Value* LLVMUtils::lfortran_str_convert_kind(
        llvm::Value* src_data, llvm::Value* src_len,
        int32_t src_kind, int32_t dest_kind) {
        std::string runtime_func_name = "_lfortran_str_convert_kind";
        llvm::Function *fn = LLVM::get_or_declare_function(*module, runtime_func_name,
            i8_ptr,
            {
                i8_ptr,
                i8_ptr,
                i64,
                i32,
                i32
            });
        llvm::Value* allocator = get_allocator(module);
        return builder->CreateCall(fn, {
            allocator,
            src_data,
            src_len,
            llvm::ConstantInt::get(i32, src_kind),
            llvm::ConstantInt::get(i32, dest_kind)
        });
    }

    llvm::Value* LLVMUtils::declare_string_constant(const ASR::StringConstant_t* str_const, bool is_const){

        /*  Don't depend on null_char.
            Fortran can represent null char is a char not as a terminating flag.
        */
        int64_t str_len = -1;
        ASRUtils::extract_value(ASRUtils::get_string_type(str_const->m_type)->m_len, str_len);

        int kind = checked_integer_cast<int>(ASRUtils::get_string_type(str_const->m_type)->m_kind);
        std::string initial_string;
        if (kind > 1) {
            initial_string = std::string(str_const->m_s);
        } else {
            initial_string = std::string(str_const->m_s, str_len);
        }

        return declare_global_string(
            ASRUtils::get_string_type(str_const->m_type),
            initial_string, is_const, "string_const");
    }

    llvm::Value* LLVMUtils::declare_constant_stringArray(Allocator &/*al*/, const ASR::ArrayConstant_t* arr_const, bool is_const){
        LCOMPILERS_ASSERT(ASRUtils::extract_physical_type(arr_const->m_type) == ASR::PointerArray)
        /*
            Array of string is just consecutive characters in memory. It's of pointerToDataArray physicalType
            We'll create a global string with the total length (all elements concatenated),
            but the descriptor should have the original element length.
        */
        std::string sequence((char*)arr_const->m_data, arr_const->m_n_data);

        // Get the element string type and its length
        ASR::String_t* elem_string = ASRUtils::get_string_type(arr_const->m_type);
        int64_t elem_len;
        ASRUtils::extract_value(elem_string->m_len, elem_len);

        // Calculate the total size (element length * kind * array size)
        int64_t total_len = elem_len * elem_string->m_kind
            * ASRUtils::get_fixed_size_of_array(arr_const->m_type);
        LCOMPILERS_ASSERT((int64_t)sequence.size() == total_len)

        // For DescriptorString, we need to create a global variable with the correct initializer
        if(elem_string->m_physical_type == ASR::DescriptorString){
            // Create the character array type [total_len x i8]
            llvm::ArrayType *char_array_type = llvm::ArrayType::get(llvm::Type::getInt8Ty(context), total_len);

            // Create the constant data
            llvm::Constant *const_data_as_array = llvm::ConstantDataArray::getString(context, sequence, false);

            // Create global variable for the character data. When this array
            // constant initializes a writable global (e.g. a CHARACTER array in
            // a DATA-initialized common block / struct), the backing buffer must
            // be writable too, otherwise a later assignment to an element would
            // write into read-only memory and fault at runtime.
            llvm::GlobalVariable *global_string_as_array = new llvm::GlobalVariable(
                *module,
                char_array_type,
                is_const,
                llvm::GlobalValue::PrivateLinkage,
                const_data_as_array,
                "stringArray_const_data"
            );

            // Create GEP to get pointer to the data
            llvm::Value *zero_const = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 0);
            llvm::Constant *char_ptr = llvm::ConstantExpr::getInBoundsGetElementPtr(
                char_array_type,
                global_string_as_array,
                {zero_const, zero_const});

            // Create the descriptor with the element length (not total length)
            llvm::Constant* len_constant = llvm::ConstantInt::get(context, llvm::APInt(64, elem_len));
            llvm::Constant* string_descriptor_constant = llvm::ConstantStruct::get(
                llvm::dyn_cast<llvm::StructType>(string_descriptor),
                {char_ptr, len_constant});

            // Create global variable for the descriptor
            llvm::GlobalVariable* global_string_desc = new llvm::GlobalVariable(
                *module,
                string_descriptor,
                true,  // is_const
                llvm::GlobalValue::PrivateLinkage,
                string_descriptor_constant,
                "stringArray_const");

            return global_string_desc;
        } else {
            throw LCompilersException("Unhandled case");
        }
    }
    llvm::Constant* LLVMUtils::declare_global_string_view(ASR::String_t* str,
            llvm::Constant* data, const std::string &name) {
        int64_t len = 0;
        ASRUtils::extract_value(str->m_len, len);
        llvm::Constant* descriptor = llvm::ConstantStruct::get(
            llvm::cast<llvm::StructType>(string_descriptor),
            {llvm::ConstantExpr::getBitCast(data, character_type),
                llvm::ConstantInt::get(context, llvm::APInt(64, len))});
        return new llvm::GlobalVariable(*module, string_descriptor, false,
            llvm::GlobalValue::PrivateLinkage, descriptor, name);
    }

    llvm::Value* LLVMUtils::declare_global_string(
        ASR::String_t* str, std::string initial_data, bool is_const, std::string name,
        llvm::GlobalValue::LinkageTypes linkage,
        std::string data_name,
        bool is_allocatable_or_pointer,
        bool is_external_data){
        if (data_name.empty()) {
            data_name = name + "_data";
        }
        int64_t len = 0; 
        if (str->m_len_kind == ASR::AssumedLength) {
            // For assumed length, use the actual length of initial_data
            len = initial_data.size();
        } else {
            ASRUtils::extract_value(str->m_len, len);
        }

        llvm::Constant* len_constant = llvm::ConstantInt::get(context, llvm::APInt(64, len));
        llvm::Constant* string_constant;
        // setup global string constant (llvm array of i8)
        if (is_allocatable_or_pointer || str->m_len_kind == ASR::DeferredLength) {
            string_constant = llvm::ConstantPointerNull::get(character_type);
            LCOMPILERS_ASSERT_MSG(
                initial_data.size() == 0,
                "Can't declare global-allocatable-string variable with initial value"
            )
        } else {
            switch(str->m_len_kind){
                case ASR::AssumedLength:
                case ASR::ExpressionLength:{
                    if (str->m_len_kind == ASR::ExpressionLength) {
                        LCOMPILERS_ASSERT_MSG(
                            ASRUtils::is_value_constant(str->m_len),
                            "Global variable should have constant-compile-time known length"
                        );
                    }
                    int kind = checked_integer_cast<int>(str->m_kind);
                    // Type -> [len * kind x i8]
                    llvm::ArrayType *char_array_type = llvm::ArrayType::get(llvm::Type::getInt8Ty(context), len * kind);
                    llvm::Constant *global_string_as_array = nullptr;
                    if (is_external_data) {
                        global_string_as_array = module->getOrInsertGlobal(
                            data_name, char_array_type);
                    } else {
                        // [len * kind x i8] c "DATA HERE"
                        llvm::Constant* const_data_as_array {};
                        {
                            std::string initial_data_padded = std::string(initial_data);
                            if (kind == 1) {
                                initial_data_padded.resize(len, ' ');
                                const_data_as_array = llvm::ConstantDataArray::getString(context, initial_data_padded, false);
                            } else if (kind == 2 || kind == 4) {
                                std::vector<uint8_t> bytes = LCompilers::utf8_to_unicode_bytes(initial_data_padded, kind);
                                size_t orig_count = bytes.size() / kind;
                                bytes.resize(len * kind, 0x00);
                                // Pad remaining slots with space character (0x20)
                                for (size_t idx = orig_count; idx < (size_t)len; ++idx) {
                                    bytes[idx * kind] = 0x20; // space
                                    for (int b = 1; b < kind; ++b) bytes[idx * kind + b] = 0x00;
                                }
                                const_data_as_array = llvm::ConstantDataArray::get(context, bytes);
                            } else {
                                initial_data_padded.resize(len * kind, ' ');
                                const_data_as_array = llvm::ConstantDataArray::getString(context, initial_data_padded, false);
                            }
                        }
                        // global [len * kind x i8] c "DATA HERE"
                        global_string_as_array = new llvm::GlobalVariable(
                            *module,
                            char_array_type,
                            is_const,
                            linkage,
                            const_data_as_array,
                            data_name
                        );
                    }
                    llvm::Value *zero_const = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 0);
                    // i8* getelementptr inbounds ( global [len * kind x i8] c "DATA HERE", i32 0, i32 0)
                    llvm::Constant *char_ptr = llvm::ConstantExpr::getInBoundsGetElementPtr(
                        char_array_type,
                        global_string_as_array,
                        {zero_const, zero_const});
                    string_constant = char_ptr;
                    break;
                }
                default:
                    throw LCompilersException("Wrong physicalType for global string declaration");
            }
        }
        // Declare the global string based on its physical type
        switch(str->m_physical_type) {
            case ASR::DescriptorString:{
                llvm::Constant* string_descriptor_constant = llvm::ConstantStruct::get(
                    llvm::dyn_cast<llvm::StructType>(string_descriptor),
                    {string_constant, len_constant});
                llvm::GlobalVariable* global_string_desc = new llvm::GlobalVariable(
                        *module,
                        string_descriptor, false,
                        is_external_data ? llvm::GlobalValue::PrivateLinkage : linkage,
                        string_descriptor_constant,
                        name);
                return global_string_desc;
            }
            default:
                throw LCompilersException("Unhandled string physical type");
        }
    }

// Ugly function
// Refactor this (Try to use exisiting functinoalities)

llvm::Value* LLVMUtils::handle_global_nonallocatable_stringArray(
    Allocator& /*al*/, ASR::Array_t* array_t,
    ASR::expr_t* array_init, std::string name,
    std::string data_name, llvm::GlobalValue::LinkageTypes data_linkage,
    bool is_external_data)
{
    LCOMPILERS_ASSERT(array_t->m_physical_type == ASR::PointerArray)

    // 1. Extract element length
    ASR::String_t* elem_string = ASRUtils::get_string_type(array_t->m_type);
    int64_t elem_len = 0;
    ASRUtils::extract_value(elem_string->m_len, elem_len);
    
    // 2. Calculate total length for the data block without the fake_string hack
    int64_t num_elements = ASRUtils::get_fixed_size_of_array((ASR::ttype_t*)array_t);
    int kind = checked_integer_cast<int>(elem_string->m_kind);
    int64_t elem_size = elem_len * kind;
    int64_t total_len = elem_size * num_elements;

    llvm::Constant* len_constant = llvm::ConstantInt::get(context, llvm::APInt(64, elem_len));
    llvm::Constant* string_constant = nullptr;

    // 3. Handle data initialization based on length kind
    switch (elem_string->m_len_kind) {
        case ASR::DeferredLength: {
            // MUST use LFortran's internal character_type to avoid pointer mismatch
            string_constant = llvm::ConstantPointerNull::get(character_type);
            break;
        }
        case ASR::ExpressionLength: {
            llvm::ArrayType *char_array_type = llvm::ArrayType::get(llvm::Type::getInt8Ty(context), total_len);
            llvm::Constant *global_string_as_array = nullptr;
            if (is_external_data) {
                global_string_as_array = module->getOrInsertGlobal(
                    data_name, char_array_type);
            } else {
                llvm::Constant *const_data_as_array = nullptr;
                if (data_linkage == llvm::GlobalValue::CommonLinkage) {
                    // A common symbol must be zero initialized
                    const_data_as_array = llvm::ConstantAggregateZero::get(char_array_type);
                } else if (array_init && ASR::is_a<ASR::ArrayBroadcast_t>(*array_init)) {
                    ASR::ArrayBroadcast_t* broadcast = ASR::down_cast<ASR::ArrayBroadcast_t>(array_init);
                    ASR::expr_t* elem = ASRUtils::expr_value(broadcast->m_array);
                    if (elem == nullptr) elem = broadcast->m_array;
                    LCOMPILERS_ASSERT(ASR::is_a<ASR::StringConstant_t>(*elem));
                    ASR::StringConstant_t* sc = ASR::down_cast<ASR::StringConstant_t>(elem);
                    std::string elem_str = ASRUtils::string_constant_storage(
                        sc, elem_len, kind);
                    bool all_zero = std::all_of(elem_str.begin(), elem_str.end(),
                        [](char c) { return c == '\0'; });
                    if (all_zero || total_len == 0) {
                        const_data_as_array = llvm::ConstantAggregateZero::get(char_array_type);
                    } else {
                        std::string sequence;
                        sequence.reserve(static_cast<size_t>(total_len));
                        for (int64_t i = 0; i < num_elements; i++) {
                            sequence.append(elem_str);
                        }
                        const_data_as_array = llvm::ConstantDataArray::getString(context, sequence, false);
                    }
                } else {
                    std::string sequence("");
                    if (array_init) {
                        LCOMPILERS_ASSERT(ASR::is_a<ASR::ArrayConstant_t>(*array_init));
                        ASR::ArrayConstant_t* arrayConst_t = ASR::down_cast<ASR::ArrayConstant_t>(array_init);
                        ASR::String_t* literal_elem_string =
                            ASRUtils::get_string_type(arrayConst_t->m_type);
                        int64_t literal_elem_len = 0;
                        ASRUtils::extract_value(literal_elem_string->m_len, literal_elem_len);
                        const char* raw = (const char*)arrayConst_t->m_data;
                        sequence.reserve(total_len);
                        int64_t literal_elem_size = literal_elem_len * kind;
                        for (int64_t i = 0; i < num_elements; i++) {
                            std::string element(raw + i * literal_elem_size,
                                std::min(literal_elem_size, elem_size));
                            ASRUtils::resize_character_storage(element, elem_len, kind);
                            sequence.append(element);
                        }
                    }
                    ASRUtils::resize_character_storage(sequence, elem_len * num_elements, kind);
                    const_data_as_array = llvm::ConstantDataArray::getString(context, sequence, false);
                }

                global_string_as_array = new llvm::GlobalVariable(
                    *module, char_array_type, false,
                    data_linkage, const_data_as_array, data_name
                );
            }

            llvm::Value *zero_const = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 0);
            string_constant = llvm::ConstantExpr::getInBoundsGetElementPtr(
                char_array_type, global_string_as_array, {zero_const, zero_const}
            );
            break;
        }
        default: {
            throw LCompilersException("Wrong len_kind for global string declaration");
        }
    }

    // 4. Create and return the descriptor
    switch (elem_string->m_physical_type) {
        case ASR::DescriptorString: {
            llvm::Constant* string_descriptor_constant = llvm::ConstantStruct::get(
                llvm::dyn_cast<llvm::StructType>(string_descriptor), {string_constant, len_constant}
            );

            return new llvm::GlobalVariable(
                *module, string_descriptor, false, 
                llvm::GlobalValue::PrivateLinkage, string_descriptor_constant, name
            );
        }
        default: {
            throw LCompilersException("Unhandled string physical type in global array");
        }
    }
}
    llvm::Value* LLVMUtils::is_equal_pointer_string(llvm::Value* left, llvm::Value* right)
    {
        str_cmp_itr = LLVMUtils::CreateAlloca(llvm::Type::getInt32Ty(context));
        llvm::Value* null_char = llvm::ConstantInt::get(llvm::Type::getInt8Ty(context),
                                                    llvm::APInt(8, '\0'));
        llvm::Value* idx = str_cmp_itr;
        LLVM::CreateStore(*builder,
            llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), llvm::APInt(32, 0)),
            idx);
        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        start_new_block(loophead);
        {
            llvm::Value* i = LLVMUtils::CreateLoad2(llvm::Type::getInt32Ty(context), idx);
            llvm::Value* l = LLVMUtils::CreateLoad2(llvm::Type::getInt8Ty(context), create_ptr_gep2(
                llvm::Type::getInt8Ty(context), left, i));
            llvm::Value* r = LLVMUtils::CreateLoad2(llvm::Type::getInt8Ty(context), create_ptr_gep2(
                llvm::Type::getInt8Ty(context), right, i));
            llvm::Value *cond = builder->CreateAnd(
                builder->CreateICmpNE(l, null_char),
                builder->CreateICmpNE(r, null_char)
            );
            cond = builder->CreateAnd(cond, builder->CreateICmpEQ(l, r));
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        start_new_block(loopbody);
        {
            llvm::Value* i = LLVMUtils::CreateLoad2(llvm::Type::getInt32Ty(context), idx);
            i = builder->CreateAdd(i, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                    llvm::APInt(32, 1)));
            LLVM::CreateStore(*builder, i, idx);
        }

        builder->CreateBr(loophead);

        // end
        start_new_block(loopend);
        llvm::Value* i = LLVMUtils::CreateLoad2(llvm::Type::getInt32Ty(context), idx);
        llvm::Value* l = LLVMUtils::CreateLoad2(llvm::Type::getInt8Ty(context), create_ptr_gep2(
            llvm::Type::getInt8Ty(context), left, i));
        llvm::Value* r = LLVMUtils::CreateLoad2(llvm::Type::getInt8Ty(context), create_ptr_gep2(
            llvm::Type::getInt8Ty(context), right, i));
        return builder->CreateICmpEQ(l, r);
    }

    llvm::Value* LLVMUtils::is_equal_descriptor_string(llvm::Value* left, llvm::Value* right,
        ASR::String_t* type /*left and right are assumed to have single type*/)
    {
        if (left->getType() == string_descriptor) {
            llvm::Value* tmp = CreateAlloca(string_descriptor);
            builder->CreateStore(left, tmp);
            left = tmp;
        }

        if (right->getType() == string_descriptor) {
            llvm::Value* tmp =  CreateAlloca(string_descriptor);
            builder->CreateStore(right, tmp);
            right = tmp;
        }

        llvm::Value* l_str_data, *l_str_len;
        llvm::Value* r_str_data, *r_str_len;
        std::tie(l_str_data, l_str_len) = get_string_length_data(type, left);
        std::tie(r_str_data, r_str_len) = get_string_length_data(type, right);

        /* Equivalent in C++
            bool result = true;
            if(l_str_len != r_str_len){
                result = false;
            } else {
                int i = 0;
                while(i < l_str_len){
                    if(l_str_data[i] != r_str_data[i++]){
                        result = false;
                        break;
                    } else {
                        continue;
                    }
                }
            }
        */
        llvm::Type* const res_type = llvm::Type::getInt1Ty(context);
        llvm::Type* const i64_t = llvm::Type::getInt64Ty(context);
        llvm::Type* const i8_t = llvm::Type::getInt8Ty(context);
        llvm::Value* const is_matching_strings = builder->CreateAlloca(res_type, nullptr, "is_matching_strings");
        builder->CreateStore(llvm::ConstantInt::get(res_type, true), is_matching_strings);


        { /* Outter if-else */
            llvm::Value *cond = builder->CreateICmpNE(l_str_len, r_str_len);
            llvm::BasicBlock *thenBB = llvm::BasicBlock::Create(context, "then");
            llvm::BasicBlock *elseBB = llvm::BasicBlock::Create(context, "else");
            llvm::BasicBlock *ifcont = llvm::BasicBlock::Create(context, "ifcont");
            builder->CreateCondBr(cond, thenBB, elseBB);

            start_new_block(thenBB);
            { // then
                builder->CreateStore(llvm::ConstantInt::get(res_type, false), is_matching_strings);
                builder->CreateBr(ifcont);
            }

            start_new_block(elseBB);
            { // else (while loop)
                llvm::Value* i = builder->CreateAlloca(i64_t, nullptr, "i");
                builder->CreateStore(llvm::ConstantInt::get(i64_t, llvm::APInt(64, 0)), i);

                llvm::BasicBlock* loop_head = llvm::BasicBlock::Create(context, "loop.head");
                llvm::BasicBlock* loop_body = llvm::BasicBlock::Create(context, "loop.body");
                llvm::BasicBlock* loop_end  = llvm::BasicBlock::Create(context, "loop.end");
                start_new_block(loop_head);
                { // loop head
                    llvm::Value* cond = builder->CreateICmpSLT(builder->CreateLoad(i64_t, i), l_str_len);
                    builder->CreateCondBr(cond, loop_body, loop_end);
                }
                start_new_block(loop_body);
                { // loop body (inner if-else)
                    llvm::BasicBlock *thenBB = llvm::BasicBlock::Create(context, "then");
                    llvm::BasicBlock *elseBB = llvm::BasicBlock::Create(context, "else");

                    llvm::Value* l_char = builder->CreateLoad(i8_t, builder->CreateGEP(i8_t, l_str_data, builder->CreateLoad(i64_t, i)));
                    llvm::Value* r_char = builder->CreateLoad(i8_t, builder->CreateGEP(i8_t, r_str_data, builder->CreateLoad(i64_t, i)));

                    llvm::Value* cond = builder->CreateICmpNE(l_char, r_char);

                    /* i++ */
                    builder->CreateStore(builder->CreateAdd(builder->CreateLoad(i64_t, i), llvm::ConstantInt::get(context, llvm::APInt(64, 1))), i);

                    builder->CreateCondBr(cond, thenBB, elseBB);

                    start_new_block(thenBB);
                    { // then
                        builder->CreateStore(llvm::ConstantInt::get(res_type, false), is_matching_strings);
                        builder->CreateBr(loop_end);
                    }
                    start_new_block(elseBB);
                    { // else
                        builder->CreateBr(loop_head);
                    }
                }
                start_new_block(loop_end); // Do nothing
            }
            start_new_block(ifcont); // Do nothing
        }
        return builder->CreateLoad(res_type, is_matching_strings);
    }


    llvm::Value* LLVMUtils::is_equal_by_value(llvm::Value* left, llvm::Value* right,
                                              llvm::Module* module, ASR::ttype_t* asr_type) {
        switch( asr_type->type ) {
            case ASR::ttypeType::Integer: {
                return builder->CreateICmpEQ(left, right);
            }
            case ASR::ttypeType::Logical: {
                llvm::Value* left_i32 = builder->CreateZExt(left, llvm::Type::getInt32Ty(context));
                llvm::Value* right_i32 = builder->CreateZExt(right, llvm::Type::getInt32Ty(context));
                return builder->CreateICmpEQ(left_i32, right_i32);
            }
            case ASR::ttypeType::Real: {
                return builder->CreateFCmpOEQ(left, right);
            }
            case ASR::ttypeType::String: {
                ASR::string_physical_typeType string_type = ASR::down_cast<ASR::String_t>(asr_type)->m_physical_type;
                if (string_type == ASR::string_physical_typeType::CChar)
                    return is_equal_pointer_string(left, right);
                else
                    return is_equal_descriptor_string(left, right, ASRUtils::get_string_type(asr_type));
            }
            case ASR::ttypeType::Tuple: {
                ASR::Tuple_t* tuple_type = ASR::down_cast<ASR::Tuple_t>(asr_type);
                return tuple_api->check_tuple_equality(left, right, tuple_type, context,
                                                       builder, module);
            }
            case ASR::ttypeType::List: {
                ASR::List_t* list_type = ASR::down_cast<ASR::List_t>(asr_type);
                return list_api->check_list_equality(left, right, list_type->m_type,
                                                     context, builder, module);
            }
            case ASR::ttypeType::Allocatable: {
                ASR::ttype_t* contained_type = ASR::down_cast<ASR::Allocatable_t>(asr_type)->m_type;
                if (ASR::is_a<ASR::String_t>(*contained_type))
                    return is_equal_by_value(left, right, module, contained_type);

                throw LCompilersException("LLVMUtils::is_equal_by_value isn't implemented for Allocatable " +
                                          ASRUtils::type_to_str_python_expr(contained_type, nullptr));
            }
            default: {
                throw LCompilersException("LLVMUtils::is_equal_by_value isn't implemented for " +
                                          ASRUtils::type_to_str_python_expr(asr_type, nullptr));
            }
        }
    }

    llvm::Value* LLVMUtils::is_integer_ineq(llvm::Value* left, llvm::Value* right,
                                            int8_t overload_id) {
        llvm::CmpInst::Predicate pred;
        switch( overload_id ) {
            case 0: {
                pred = llvm::CmpInst::Predicate::ICMP_SLT;
                break;
            }
            case 1: {
                pred = llvm::CmpInst::Predicate::ICMP_SLE;
                break;
            }
            case 2: {
                pred = llvm::CmpInst::Predicate::ICMP_SGT;
                break;
            }
            case 3: {
                pred = llvm::CmpInst::Predicate::ICMP_SGE;
                break;
            }
            default: {
                throw CodeGenError("Un-recognized overload-id: " + std::to_string(overload_id));
            }
        }
        return builder->CreateICmp(pred, left, right);
    }

    llvm::Value* LLVMUtils::is_ineq_by_value(llvm::Value* left, llvm::Value* right,
                                             llvm::Module* module, ASR::ttype_t* asr_type,
                                             int8_t overload_id) {
        /**
         * overloads:
         *  0    <
         *  1    <=
         *  2    >
         *  3    >=
         */
        llvm::CmpInst::Predicate pred;

        switch( asr_type->type ) {
            case ASR::ttypeType::Integer:
            case ASR::ttypeType::Logical: {
                if( asr_type->type == ASR::ttypeType::Logical ) {
                    left = builder->CreateZExt(left, llvm::Type::getInt32Ty(context));
                    right = builder->CreateZExt(right, llvm::Type::getInt32Ty(context));
                }
                return is_integer_ineq(left, right, overload_id);
            }
            case ASR::ttypeType::Real: {
                switch( overload_id ) {
                    case 0: {
                        pred = llvm::CmpInst::Predicate::FCMP_OLT;
                        break;
                    }
                    case 1: {
                        pred = llvm::CmpInst::Predicate::FCMP_OLE;
                        break;
                    }
                    case 2: {
                        pred = llvm::CmpInst::Predicate::FCMP_OGT;
                        break;
                    }
                    case 3: {
                        pred = llvm::CmpInst::Predicate::FCMP_OGE;
                        break;
                    }
                    default: {
                        throw CodeGenError("Un-recognized overload-id: " + std::to_string(overload_id));
                    }
                }
                return builder->CreateFCmp(pred, left, right);
            }
            case ASR::ttypeType::String: {
                str_cmp_itr = LLVMUtils::CreateAlloca(llvm::Type::getInt32Ty(context));
                llvm::Value* null_char = llvm::ConstantInt::get(llvm::Type::getInt8Ty(context),
                                                            llvm::APInt(8, '\0'));
                llvm::Value* idx = str_cmp_itr;
                LLVM::CreateStore(*builder,
                    llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), llvm::APInt(32, 0)),
                    idx);
                llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
                llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
                llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

                // head
                start_new_block(loophead);
                {
                    llvm::Value* i = LLVMUtils::CreateLoad2(llvm::Type::getInt32Ty(context), idx);
                    llvm::Value* l = LLVMUtils::CreateLoad2(llvm::Type::getInt8Ty(context),
                        create_ptr_gep2(llvm::Type::getInt8Ty(context), left, i));
                    llvm::Value* r = LLVMUtils::CreateLoad2(llvm::Type::getInt8Ty(context),
                        create_ptr_gep2(llvm::Type::getInt8Ty(context), right, i));
                    llvm::Value *cond = builder->CreateAnd(
                        builder->CreateICmpNE(l, null_char),
                        builder->CreateICmpNE(r, null_char)
                    );
                    switch( overload_id ) {
                        case 0: {
                            pred = llvm::CmpInst::Predicate::ICMP_ULT;
                            break;
                        }
                        case 1: {
                            pred = llvm::CmpInst::Predicate::ICMP_ULE;
                            break;
                        }
                        case 2: {
                            pred = llvm::CmpInst::Predicate::ICMP_UGT;
                            break;
                        }
                        case 3: {
                            pred = llvm::CmpInst::Predicate::ICMP_UGE;
                            break;
                        }
                        default: {
                            throw CodeGenError("Un-recognized overload-id: " + std::to_string(overload_id));
                        }
                    }
                    cond = builder->CreateAnd(cond, builder->CreateICmp(pred, l, r));
                    builder->CreateCondBr(cond, loopbody, loopend);
                }

                // body
                start_new_block(loopbody);
                {
                    llvm::Value* i = LLVMUtils::CreateLoad2(llvm::Type::getInt32Ty(context), idx);
                    i = builder->CreateAdd(i, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                            llvm::APInt(32, 1)));
                    LLVM::CreateStore(*builder, i, idx);
                }

                builder->CreateBr(loophead);

                // end
                start_new_block(loopend);
                llvm::Value* i = LLVMUtils::CreateLoad2(llvm::Type::getInt32Ty(context), idx);
                llvm::Value* l = LLVMUtils::CreateLoad2(llvm::Type::getInt8Ty(context),
                    create_ptr_gep2(llvm::Type::getInt8Ty(context), left, i));
                llvm::Value* r = LLVMUtils::CreateLoad2(llvm::Type::getInt8Ty(context),
                    create_ptr_gep2(llvm::Type::getInt8Ty(context), right, i));
                return builder->CreateICmpULT(l, r);
            }
            case ASR::ttypeType::Tuple: {
                ASR::Tuple_t* tuple_type = ASR::down_cast<ASR::Tuple_t>(asr_type);
                return tuple_api->check_tuple_inequality(left, right, tuple_type, context,
                                                       builder, module, overload_id);
            }
            case ASR::ttypeType::List: {
                ASR::List_t* list_type = ASR::down_cast<ASR::List_t>(asr_type);
                return list_api->check_list_inequality(left, right, list_type->m_type,
                                                     context, builder, module,
                                                     overload_id);
            }
            default: {
                throw LCompilersException("LLVMUtils::is_ineq_by_value isn't implemented for " +
                                          ASRUtils::type_to_str_python_expr(asr_type, nullptr));
            }
        }
    }
    llvm::Value* LLVMUtils::get_class_type_size_from_vptr(llvm::Value* vptr) {
        llvm::Type* i8_ptr = llvm::Type::getInt8Ty(context)->getPointerTo();
        llvm::Type* i64_type = llvm::Type::getInt64Ty(context);
        llvm::StructType* type_info_prefix = llvm::StructType::get(context, {i8_ptr, i8_ptr}, false);

        llvm::Value* vptr_i8 = builder->CreateBitCast(vptr, i8_ptr->getPointerTo());
        llvm::Value* typeinfo_ptr_ptr = create_ptr_gep2(
            i8_ptr, vptr_i8, llvm::ConstantInt::get(i64_type, -1, true));
        llvm::Value* typeinfo_ptr = CreateLoad2(i8_ptr, typeinfo_ptr_ptr);
        llvm::Value* typeinfo_cast = builder->CreateBitCast(
            typeinfo_ptr, type_info_prefix->getPointerTo());
        llvm::Value* size_ptr = create_gep2(type_info_prefix, typeinfo_cast, 1);
        llvm::Value* size_i8 = CreateLoad2(i8_ptr, size_ptr);
        return builder->CreatePtrToInt(size_i8, i64_type);
    }

    llvm::Value* LLVMUtils::get_class_type_tag_from_vptr(llvm::Value* vptr) {
        llvm::Type* i8_ptr = llvm::Type::getInt8Ty(context)->getPointerTo();
        llvm::Type* i64_type = llvm::Type::getInt64Ty(context);
        llvm::StructType* type_info_prefix = llvm::StructType::get(context, {i8_ptr, i8_ptr}, false);

        llvm::Value* vptr_i8 = builder->CreateBitCast(vptr, i8_ptr->getPointerTo());
        llvm::Value* typeinfo_ptr_ptr = create_ptr_gep2(
            i8_ptr, vptr_i8, llvm::ConstantInt::get(i64_type, -1, true));
        llvm::Value* typeinfo_ptr = CreateLoad2(i8_ptr, typeinfo_ptr_ptr);
        llvm::Value* typeinfo_cast = builder->CreateBitCast(
            typeinfo_ptr, type_info_prefix->getPointerTo());
        llvm::Value* tag_ptr = create_gep2(type_info_prefix, typeinfo_cast, 0);
        llvm::Value* tag_i8 = CreateLoad2(i8_ptr, tag_ptr);
        return builder->CreatePtrToInt(tag_i8, llvm::Type::getInt32Ty(context));
    }

    void LLVMUtils::init_string_descriptors(llvm::Value* data_mem,
            llvm::Value* num_elements, llvm::Value* str_len) {
        llvm::Type* i64_ty = llvm::Type::getInt64Ty(context);

        llvm::Value* desc_arr = builder->CreateBitCast(
            data_mem, string_descriptor->getPointerTo());
        llvm::Value* idx = CreateAlloca(i64_ty);
        builder->CreateStore(llvm::ConstantInt::get(i64_ty, 0), idx);
        create_loop("str_desc_init", [&]() {
            return builder->CreateICmpSLT(
                CreateLoad2(i64_ty, idx), num_elements);
        }, [&]() {
            llvm::Value* ci = CreateLoad2(i64_ty, idx);
            llvm::Value* dp = builder->CreateInBoundsGEP(
                string_descriptor, desc_arr, ci);
            llvm::Value* char_buf = LLVMArrUtils::lfortran_malloc(
                context, *module, *builder, str_len);
            builder->CreateMemSet(char_buf,
                llvm::ConstantInt::get(context, llvm::APInt(8, 32)),
                str_len, llvm::MaybeAlign());
            builder->CreateStore(char_buf,
                create_gep2(string_descriptor, dp, 0));
            builder->CreateStore(str_len,
                create_gep2(string_descriptor, dp, 1));
            builder->CreateStore(builder->CreateAdd(ci,
                llvm::ConstantInt::get(i64_ty, 1)), idx);
        });
    }

    void LLVMUtils::init_mold_upoly_array_data(
            llvm::Value* wrapper, llvm::Value* mold_vptr_or_wrapper,
            llvm::Type* class_type, llvm::Value* num_elements,
            bool mold_is_static_vptr,
            const std::function<void()>& on_allocation_failure) {
        // Copy vptr from mold (static, or loaded from mold's wrapper)
        llvm::Value* mold_vptr = mold_is_static_vptr
            ? mold_vptr_or_wrapper
            : CreateLoad2(vptr_type, create_gep2(class_type, mold_vptr_or_wrapper, 0));
        builder->CreateStore(mold_vptr,
            create_gep2(class_type, wrapper, 0));

        llvm::Value* elem_size = get_class_type_size_from_vptr(mold_vptr);

        // Allocate zeroed data: num_elements * elem_size bytes
        llvm::Value* total_data_bytes = builder->CreateMul(
            num_elements, elem_size);
        llvm::Value* data_mem = LLVMArrUtils::lfortran_malloc(
            context, *module, *builder, total_data_bytes);
        check_allocation(data_mem, total_data_bytes, on_allocation_failure);
        builder->CreateMemSet(data_mem,
            llvm::ConstantInt::get(context, llvm::APInt(8, 0)),
            total_data_bytes, llvm::MaybeAlign());

        // Store data in wrapper's data field (field 1)
        builder->CreateStore(builder->CreateBitCast(data_mem,
                class_type->getStructElementType(1)),
            create_gep2(class_type, wrapper, 1));

        // For string types, initialize each string descriptor.
        // String type tag: ttypeType::String(=4) + kind(=1) = 5
        // For derived types, run default component initialization on each
        // element via vptr[-2] (_value_copy_ with null source and
        // initialize_storage=true); for other intrinsic types that call is a
        // no-op.
        if (!mold_is_static_vptr) {
            llvm::Value* type_tag = get_class_type_tag_from_vptr(mold_vptr);
            llvm::Value* is_string = builder->CreateICmpEQ(type_tag,
                llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 5));

            create_if_else(is_string, [&]() {
                // Get string length from mold's data (a string_descriptor)
                llvm::Value* mold_data = CreateLoad2(i8_ptr,
                    create_gep2(class_type, mold_vptr_or_wrapper, 1));
                llvm::Value* mold_str_desc = builder->CreateBitCast(
                    mold_data, string_descriptor->getPointerTo());
                llvm::Value* str_len = CreateLoad2(
                    llvm::Type::getInt64Ty(context),
                    create_gep2(string_descriptor, mold_str_desc, 1));
                init_string_descriptors(data_mem, num_elements, str_len);
            }, [&]() {
                llvm::Type* i64_ty = llvm::Type::getInt64Ty(context);
                llvm::Value* vptr_i8pp = builder->CreateBitCast(
                    mold_vptr, i8_ptr->getPointerTo());
                llvm::Value* vcopy_slot = create_ptr_gep2(
                    i8_ptr, vptr_i8pp, llvm::ConstantInt::get(i64_ty, -2, true));
                llvm::Value* vcopy_i8 = CreateLoad2(i8_ptr, vcopy_slot);
                llvm::Value* vcopy_fn = builder->CreateBitCast(
                    vcopy_i8, struct_value_copy_functype->getPointerTo());
                llvm::Value* idx = CreateAlloca(i64_ty);
                builder->CreateStore(llvm::ConstantInt::get(i64_ty, 0), idx);
                create_loop("mold_init_elem", [&]() {
                    return builder->CreateICmpSLT(
                        CreateLoad2(i64_ty, idx), num_elements);
                }, [&]() {
                    llvm::Value* ci = CreateLoad2(i64_ty, idx);
                    llvm::Value* byte_off = builder->CreateMul(ci, elem_size);
                    llvm::Value* elem_ptr = CreateInBoundsGEP2(
                        llvm::Type::getInt8Ty(context), data_mem, {byte_off});
                    builder->CreateCall(struct_value_copy_functype, vcopy_fn, {
                        llvm::ConstantPointerNull::get(i8_ptr),
                        elem_ptr,
                        llvm::ConstantInt::getTrue(context),
                        llvm::ConstantInt::getFalse(context),
                        llvm::ConstantInt::getFalse(context)
                    });
                    builder->CreateStore(builder->CreateAdd(ci,
                        llvm::ConstantInt::get(i64_ty, 1)), idx);
                });
            });
        }
    }

    llvm::Value* LLVMUtils::get_polymorphic_array_data_ptr(llvm::Value* base_ptr, llvm::Value* idx, llvm::Value* vptr) {
        llvm::Type* i8_type = llvm::Type::getInt8Ty(context);
        llvm::Type* i64_type = llvm::Type::getInt64Ty(context);

        llvm::Value* elem_size = get_class_type_size_from_vptr(vptr);
        llvm::Value* idx_i64 = builder->CreateSExtOrTrunc(idx, i64_type);
        llvm::Value* byte_offset = builder->CreateMul(idx_i64, elem_size);
        llvm::Value* base_ptr_i8 = builder->CreateBitCast(base_ptr, i8_type->getPointerTo());
        return CreateInBoundsGEP2(i8_type, base_ptr_i8, {byte_offset});
    }
    llvm::Value* LLVMUtils::consolidate_char_descriptors(
            llvm::Value* descs_i8, llvm::Value* n_elems_i64) {
        llvm::Type* str_desc_ty = string_descriptor;
        llvm::Type* i64_ty = llvm::Type::getInt64Ty(context);
        llvm::Type* i8_ty = llvm::Type::getInt8Ty(context);

        llvm::Value* descs = builder->CreateBitCast(
            descs_i8, str_desc_ty->getPointerTo());
        llvm::Value* char_len = CreateLoad2(i64_ty,
            create_gep2(str_desc_ty, descs, 1));

        llvm::Value* total_bytes = builder->CreateMul(n_elems_i64, char_len);
        llvm::Value* flat_buf = LLVMArrUtils::lfortran_malloc(
            context, *module, *builder, total_bytes);

        llvm::Value* idx = CreateAlloca(*builder, i64_ty);
        builder->CreateStore(llvm::ConstantInt::get(i64_ty, 0), idx);
        create_loop("char_consolidate", [&]() {
            return builder->CreateICmpSLT(
                CreateLoad2(i64_ty, idx), n_elems_i64);
        }, [&]() {
            llvm::Value* i = CreateLoad2(i64_ty, idx);
            llvm::Value* src_desc = create_ptr_gep2(str_desc_ty, descs, i);
            llvm::Value* src_chars = CreateLoad2(character_type,
                create_gep2(str_desc_ty, src_desc, 0));
            llvm::Value* dst_off = builder->CreateMul(i, char_len);
            llvm::Value* dst_chars = builder->CreateGEP(i8_ty, flat_buf, dst_off);
            builder->CreateMemCpy(dst_chars, llvm::MaybeAlign(),
                src_chars, llvm::MaybeAlign(), char_len);
            builder->CreateStore(
                builder->CreateAdd(i, llvm::ConstantInt::get(i64_ty, 1)), idx);
        });

        llvm::Value* result = CreateAlloca(*builder, str_desc_ty,
            nullptr, "consolidated_str");
        builder->CreateStore(flat_buf, create_gep2(str_desc_ty, result, 0));
        builder->CreateStore(char_len, create_gep2(str_desc_ty, result, 1));
        return result;
    }

    void LLVMUtils::writeback_char_to_polymorphic_descriptors(
            llvm::Value* original_descs_i8, llvm::Value* consolidated_desc,
            llvm::Value* n_elems_i64) {
        llvm::Type* str_desc_ty = string_descriptor;
        llvm::Type* i64_ty = llvm::Type::getInt64Ty(context);
        llvm::Type* i8_ty = llvm::Type::getInt8Ty(context);

        llvm::Value* descs = builder->CreateBitCast(
            original_descs_i8, str_desc_ty->getPointerTo());
        llvm::Value* flat_buf = CreateLoad2(character_type,
            create_gep2(str_desc_ty, consolidated_desc, 0));
        llvm::Value* char_len = CreateLoad2(i64_ty,
            create_gep2(str_desc_ty, consolidated_desc, 1));

        llvm::Value* idx = CreateAlloca(*builder, i64_ty);
        builder->CreateStore(llvm::ConstantInt::get(i64_ty, 0), idx);
        create_loop("char_writeback", [&]() {
            return builder->CreateICmpSLT(
                CreateLoad2(i64_ty, idx), n_elems_i64);
        }, [&]() {
            llvm::Value* i = CreateLoad2(i64_ty, idx);
            llvm::Value* src_off = builder->CreateMul(i, char_len);
            llvm::Value* src_chars = builder->CreateGEP(i8_ty, flat_buf, src_off);
            llvm::Value* dst_desc = create_ptr_gep2(str_desc_ty, descs, i);
            llvm::Value* dst_chars = CreateLoad2(character_type,
                create_gep2(str_desc_ty, dst_desc, 0));
            builder->CreateMemCpy(dst_chars, llvm::MaybeAlign(),
                src_chars, llvm::MaybeAlign(), char_len);
            builder->CreateStore(
                builder->CreateAdd(i, llvm::ConstantInt::get(i64_ty, 1)), idx);
        });
    }

    llvm::Value* LLVMUtils::expand_flat_to_char_descriptors(
            llvm::Value* flat_data, llvm::Value* char_len,
            llvm::Value* n_elems_i64) {
        llvm::Type* str_desc_ty = string_descriptor;
        llvm::Type* i64_ty = llvm::Type::getInt64Ty(context);
        llvm::Type* i8_ty = llvm::Type::getInt8Ty(context);

        // Stack-allocate the per-element string descriptors; their lifetime is
        // bounded by the enclosing call, so a heap allocation would leak.
        llvm::Value* descs = CreateAlloca(*builder, str_desc_ty, n_elems_i64);

        llvm::Value* idx = CreateAlloca(*builder, i64_ty);
        builder->CreateStore(llvm::ConstantInt::get(i64_ty, 0), idx);
        create_loop("str_expand", [&]() {
            return builder->CreateICmpSLT(
                CreateLoad2(i64_ty, idx), n_elems_i64);
        }, [&]() {
            llvm::Value* i = CreateLoad2(i64_ty, idx);
            llvm::Value* offset = builder->CreateMul(i, char_len);
            llvm::Value* elem_char = builder->CreateGEP(i8_ty, flat_data, offset);
            llvm::Value* desc_i = create_ptr_gep2(str_desc_ty, descs, i);
            builder->CreateStore(elem_char, create_gep2(str_desc_ty, desc_i, 0));
            builder->CreateStore(char_len, create_gep2(str_desc_ty, desc_i, 1));
            builder->CreateStore(
                builder->CreateAdd(i, llvm::ConstantInt::get(i64_ty, 1)), idx);
        });

        return builder->CreateBitCast(descs, i8_ptr);
    }

    llvm::Value* LLVMUtils::get_class_element_from_array(ASR::Struct_t* const class_symbol,[[maybe_unused]] ASR::StructType_t* const struct_type, 
                                llvm::Value* const array_data_ptr, llvm::Value* const idx){
        LCOMPILERS_ASSERT(class_symbol && struct_type && array_data_ptr && idx)
        LCOMPILERS_ASSERT_MSG(ASRUtils::is_class_type(&struct_type->base), "Operate on class type only")
        validate_llvm_SSA(getClassType(class_symbol, true), array_data_ptr);

        /*Class            => {Vtable*, struct_t*} */
        /*Array of classes => {Vtable*, struct_t*}* -- single Vtable + consecutive structs */
        /*class(*)         => i8* in place of struct_t* */
        llvm::Type* const data_ptr_type = getClassType(class_symbol)->getStructElementType(1);
        
        llvm::Value* const consecutive_struct_ptr = CreateLoad2(data_ptr_type,
                                                                CreateGEP2(getClassType(class_symbol), array_data_ptr, 1));

        llvm::Value* vptr_ptr = CreateGEP2(getClassType(class_symbol), array_data_ptr, 0);
        llvm::Value* vptr = CreateLoad2(vptr_type, vptr_ptr);
        llvm::Value* element_ptr_i8 = get_polymorphic_array_data_ptr(consecutive_struct_ptr, idx, vptr);
        llvm::Value* struct_element = builder->CreateBitCast(element_ptr_i8, data_ptr_type);
        
        return struct_api->create_class_view(class_symbol, struct_element, vptr);
    }

    void LLVMUtils::validate_llvm_SSA([[maybe_unused]] llvm::Type* const type_to_check_against,[[maybe_unused]] llvm::Value* const llvm_SSA){
        #if LLVM_VERSION_MAJOR < 15
            LCOMPILERS_ASSERT(type_to_check_against == llvm_SSA->getType())
        #else
            // Can't validate with llvm >=15
        #endif
    }


    void LLVMUtils::deepcopy(ASR::expr_t* src_expr, llvm::Value* src, llvm::Value* dest,
                             ASR::ttype_t* asr_dest_type,
                             ASR::ttype_t* asr_src_type, llvm::Module* module,
                             bool use_defined_assignment, llvm::Value* finalize_dest) {
        switch( ASRUtils::type_get_past_array(asr_src_type)->type ) {
            case ASR::ttypeType::Integer:
            case ASR::ttypeType::UnsignedInteger:
            case ASR::ttypeType::Real:
            case ASR::ttypeType::Logical:
            case ASR::ttypeType::Complex:
            case ASR::ttypeType::CPtr: {
                if( ASRUtils::is_array(asr_src_type) ) {
                    ASR::array_physical_typeType physical_type = ASRUtils::extract_physical_type(asr_src_type);
                    llvm::DataLayout data_layout(module->getDataLayout());
                    llvm::Type* llvm_array_type = get_type_from_ttype_t_util(src_expr,
                        ASRUtils::type_get_past_allocatable_pointer(asr_src_type), module);
                    llvm::Type* llvm_data_type = get_type_from_ttype_t_util(
                        src_expr, ASRUtils::extract_type(asr_src_type), module);
                    switch( physical_type ) {
                        case ASR::array_physical_typeType::DescriptorArray: {
                            // realloc_lhs_arrays
                            if (ASRUtils::is_allocatable(ASRUtils::expr_type(src_expr))) {
                                // Use descriptor's index type for consistent bit width (i32 or i64)
                                llvm::Type* index_type = arr_api->get_index_type();
                                unsigned index_bit_width = index_type->getIntegerBitWidth();
                                int index_kind = index_bit_width / 8;
                                uint64_t data_type_size = data_layout.getTypeAllocSize(llvm_data_type);
                                llvm::Value* num_elements = arr_api->get_array_size(llvm_array_type, src, nullptr, index_kind);
                                llvm::Value* total_memory = builder->CreateMul(num_elements,
                                    llvm::ConstantInt::get(context, llvm::APInt(index_bit_width, data_type_size)));
                                llvm::Value* ptr_to_data = arr_api->get_pointer_to_data(llvm_array_type, dest);
                                llvm::Value* dest_data  = CreateLoad2(
                                    llvm_data_type->getPointerTo(), ptr_to_data);
                                llvm::Value* reallocated_arr = LLVMArrUtils::lfortran_realloc(context, *module, *builder, dest_data, total_memory);
                                builder->CreateStore(builder->CreateBitCast(
                                    reallocated_arr, llvm_data_type->getPointerTo()), ptr_to_data);
                                // Store Offset
                                llvm::Value* offset_val = arr_api->get_offset(llvm_array_type, dest, false);
                                builder->CreateStore(llvm::ConstantInt::get(context, llvm::APInt(64, 0)),
                                                        offset_val);
                                arr_api->update_folded_offset_dynamic(llvm_array_type, dest,
                                    arr_api->get_rank(llvm_array_type, dest));
                            }
                            llvm::Value *is_allocated = arr_api->get_is_allocated_flag(src, src_expr);
                            create_if_else(is_allocated, [=]() {            
                                arr_api->copy_array(llvm_array_type, src, llvm_array_type, dest, module, src_expr, asr_src_type, false,
                                    llvm::ConstantInt::getTrue(context));
                            }, [=]() {
                            });
                            break;
                        }
                        case ASR::array_physical_typeType::FixedSizeArray: {
                            src = create_gep2(llvm_array_type, src, 0);
                            dest = create_gep2(llvm_array_type, dest, 0);
                            ASR::dimension_t* asr_dims = nullptr;
                            size_t asr_n_dims = ASRUtils::extract_dimensions_from_ttype(asr_src_type, asr_dims);
                            int64_t size = ASRUtils::get_fixed_size_of_array(asr_dims, asr_n_dims);
                            uint64_t data_size = data_layout.getTypeAllocSize(llvm_data_type);
                            llvm::Value* llvm_size = llvm::ConstantInt::get(context, llvm::APInt(32, size));
                            llvm_size = builder->CreateMul(llvm_size,
                                llvm::ConstantInt::get(context, llvm::APInt(32, data_size)));
                            builder->CreateMemCpy(dest, llvm::MaybeAlign(), src, llvm::MaybeAlign(), llvm_size);
                            break;
                        }
                        default: {
                            LCOMPILERS_ASSERT(false);
                        }
                    }
                } else {
                    LLVM::CreateStore(*builder, src, dest);
                }
                break ;
            };
            case ASR::ttypeType::String:
                if (ASRUtils::is_array(asr_src_type)) {
                    copy_fixed_size_array_of_strings(dest, src, asr_dest_type, asr_src_type);
                    break;
                }
                lfortran_str_copy(dest, src,
                    ASRUtils::get_string_type(asr_dest_type),
                    ASRUtils::get_string_type(asr_src_type),
                    /*is_dest_allocatable=*/true);
                break;
            case ASR::ttypeType::FunctionType: {
                LLVM::CreateStore(*builder, src, dest);
                break ;
            }
            case ASR::ttypeType::Allocatable: {
                ASR::Allocatable_t* alloc_type = ASR::down_cast<ASR::Allocatable_t>(asr_src_type);
                llvm::Type* llvm_type = get_type_from_ttype_t_util(src_expr, alloc_type->m_type, module);
                if( ASRUtils::is_array(alloc_type->m_type) ) {// non-primitive type
                    if (LLVM::is_llvm_pointer(*asr_src_type)) {
                        src = CreateLoad2(llvm_type->getPointerTo(), src);
                    }
                    if (ASRUtils::is_character(*alloc_type->m_type)) {
                        if (LLVM::is_llvm_pointer(*asr_dest_type)) {
                            dest = ensure_array_descriptor_on_heap(src_expr, alloc_type->m_type, llvm_type, dest);
                        }
                        llvm::Type* llvm_array_type = get_type_from_ttype_t_util(src_expr,
                            ASRUtils::type_get_past_allocatable_pointer(alloc_type->m_type), module);
                        llvm::Type* llvm_str_desc_type = get_type_from_ttype_t_util(
                            src_expr, ASRUtils::extract_type(alloc_type->m_type), module);
                        ensure_string_descriptor_on_heap(llvm_array_type, dest, llvm_str_desc_type);
                        ASR::String_t* str_t = ASR::down_cast<ASR::String_t>(
                            ASRUtils::extract_type(alloc_type->m_type));
                        // Get src string_descriptor and char data
                        llvm::Value* src_data_ptr = arr_api->get_pointer_to_data(llvm_array_type, src);
                        llvm::Value* src_str_desc = CreateLoad2(llvm_str_desc_type->getPointerTo(), src_data_ptr);
                        llvm::Value* src_char_ptr = CreateLoad2(i8_ptr, create_gep2(llvm_str_desc_type, src_str_desc, 0));
                        // The element length is a run-time value for deferred length
                        llvm::Value* str_len = get_string_length(str_t, src_str_desc);
                        llvm::Value* num_elements = arr_api->get_array_size(llvm_array_type, src, nullptr, 4);
                        llvm::Value* total_bytes = builder->CreateMul(
                            builder->CreateSExtOrBitCast(num_elements, llvm::Type::getInt64Ty(context)),
                            str_len);
                        // Reuse existing dest string_descriptor; allocate new char data and copy
                        llvm::Value* dest_data_ptr = arr_api->get_pointer_to_data(llvm_array_type, dest);
                        llvm::Value* dest_str_desc = CreateLoad2(llvm_str_desc_type->getPointerTo(), dest_data_ptr);
                        llvm::Value* new_char_data = LLVMArrUtils::lfortran_malloc(context, *module, *builder, total_bytes);
                        builder->CreateMemCpy(new_char_data, llvm::MaybeAlign(), src_char_ptr, llvm::MaybeAlign(), total_bytes);
                        // Free old char data in dest after copy (safe even if src aliases dest)
                        llvm::Value* old_char_data = CreateLoad2(i8_ptr, create_gep2(llvm_str_desc_type, dest_str_desc, 0));
                        lfortran_free(old_char_data);
                        // Update the existing dest string_descriptor with new char data and length
                        builder->CreateStore(builder->CreateBitCast(new_char_data, i8_ptr),
                            create_gep2(llvm_str_desc_type, dest_str_desc, 0));
                        builder->CreateStore(str_len,
                            create_gep2(llvm_str_desc_type, dest_str_desc, 1));
                        // Fill the array details for offset, rank, dim using existing function
                        arr_api->fill_array_details(src_expr, nullptr, src, dest,
                            alloc_type->m_type, alloc_type->m_type, module, true);
                    } else {
                        if (LLVM::is_llvm_pointer(*asr_dest_type)) {
                            dest = ensure_array_descriptor_on_heap(src_expr, alloc_type->m_type, llvm_type, dest);
                        }
                        deepcopy(src_expr, src, dest,
                                ASRUtils::type_get_past_allocatable(asr_dest_type), alloc_type->m_type,
                                module, use_defined_assignment, finalize_dest);
                    }
                } else if(ASRUtils::is_string_only(alloc_type->m_type)){ //non-primitive type (vector)
                    lfortran_str_copy(dest, src,
                        ASRUtils::get_string_type(asr_dest_type),
                        ASRUtils::get_string_type(asr_src_type),
                        ASRUtils::is_allocatable(asr_dest_type));
                } else if (ASRUtils::is_struct(*asr_src_type)) {
                    src = CreateLoad2(llvm_type->getPointerTo(), src);
                    if (ASRUtils::is_allocatable(asr_dest_type)) {
                        dest = CreateLoad2(llvm_type->getPointerTo(), dest); 
                    }
                    deepcopy(src_expr, src, dest,
                        ASRUtils::type_get_past_allocatable(asr_dest_type), alloc_type->m_type,
                        module, use_defined_assignment, finalize_dest);
                } else if (ASRUtils::is_unlimited_polymorphic_type(src_expr)) {
                    src = CreateLoad2(llvm_type->getPointerTo(), src);
                    if (ASRUtils::is_allocatable(asr_dest_type)) {
                        dest = CreateLoad2(llvm_type->getPointerTo(), dest); 
                    }
                    deepcopy(src_expr, src, dest,
                        ASRUtils::type_get_past_allocatable(asr_dest_type), alloc_type->m_type,
                        module, use_defined_assignment, finalize_dest);
                } else {
                    LLVM::CreateStore(*builder, src, dest);
                }
                break;
            }
            case ASR::ttypeType::Tuple: {
                ASR::Tuple_t* tuple_type = ASR::down_cast<ASR::Tuple_t>(asr_src_type);
                tuple_api->tuple_deepcopy(src_expr, src, dest, tuple_type, module);
                break ;
            }
            case ASR::ttypeType::UnionType: {
                // For now just do a shallow copy
                LLVM::CreateStore(*builder, src, dest);               
                break;
            }
            case ASR::ttypeType::StructType: {
                if (llvm::isa<llvm::Constant>(src) && !src->getType()->isPointerTy()) {
                    // A constant structure (a StructConstant, or a named
                    // constant holding one) is copied from storage holding
                    // its value, exactly like a variable in `a = b`. A value
                    // that refers to other globals (e.g. character data)
                    // is stored into a stack slot instead of static data:
                    // its packed string descriptors would place relocated
                    // pointers at offsets some linkers reject.
                    llvm::Constant* value = llvm::cast<llvm::Constant>(src);
                    if (value->needsRelocation()) {
                        src = CreateAlloca(value->getType());
                        builder->CreateStore(value, src);
                    } else {
                        src = new llvm::GlobalVariable(*module, value->getType(), true,
                            llvm::GlobalValue::PrivateLinkage, value, "struct_constant");
                    }
                }
                if (ASRUtils::is_unlimited_polymorphic_type(
                    ASRUtils::get_struct_sym_from_struct_expr(src_expr)) && !ASRUtils::is_array(asr_src_type) &&
                    !ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(asr_dest_type))) {
                    llvm::Type* value_llvm_type = get_type_from_ttype_t_util(
                        src_expr, ASRUtils::type_get_past_allocatable(asr_src_type), module);
                    llvm::Type* target_llvm_type = get_type_from_ttype_t_util(
                        src_expr, ASRUtils::extract_type(asr_dest_type), module);
                    src = CreateLoad2(i8_ptr, create_gep2(value_llvm_type, src, 1));
                    src = builder->CreateBitCast(src, target_llvm_type->getPointerTo());
                    src = CreateLoad2(target_llvm_type, src);
                    deepcopy(src_expr, src, dest,
                        ASRUtils::extract_type(asr_dest_type), asr_dest_type,
                        module, use_defined_assignment, finalize_dest);
                } else {
                    if (!ASRUtils::is_value_constant(src_expr) && ASRUtils::is_class_type(asr_dest_type)) {
                        if (ASRUtils::is_class_type(asr_src_type)) {
                            llvm::Value* vptr = builder->CreateBitCast(src, vptr_type->getPointerTo());
                            vptr = CreateLoad2(vptr_type, vptr);
                            builder->CreateStore(vptr, builder->CreateBitCast(
                                dest, vptr_type->getPointerTo()));
                        } else {
                            builder->CreateStore(struct_api->get_pointer_to_method(ASRUtils::symbol_get_past_external(
                                ASRUtils::get_struct_sym_from_struct_expr(src_expr)), module),
                                builder->CreateBitCast(dest, vptr_type->getPointerTo()));
                        }
                    }
                    struct_api->struct_deepcopy(src_expr, src, asr_src_type, asr_dest_type, dest, module,
                        use_defined_assignment, finalize_dest);
                }
                break;
            }
            case ASR::ttypeType::List: {
                ASR::List_t* list_type = ASR::down_cast<ASR::List_t>(asr_src_type);
                list_api->list_deepcopy(src_expr, src, dest, list_type, module);
                break ;
            }
            case ASR::ttypeType::Pointer: {
                ASR::Pointer_t* pointer_type = ASR::down_cast<ASR::Pointer_t>(asr_src_type);
                if(ASRUtils::is_string_only(ASRUtils::type_get_past_array(asr_src_type))){
                    ASR::String_t* src_str_type = ASRUtils::get_string_type(asr_src_type);
                    if (!ASRUtils::is_allocatable(asr_dest_type) &&
                        src_str_type->m_physical_type == ASR::DescriptorString) {
                        // A character *pointer* propagates by association, not by value:
                        // copy the {i8*, i64} descriptor so dest aliases src's target,
                        // exactly as the pointer descriptor-array case below does. A
                        // value copy here would both lose the aliasing and trip the
                        // NULL assert in `_lfortran_strcpy_alloc` (deferred length +
                        // non-allocatable dest), whether src is associated or not.
                        builder->CreateStore(
                            CreateLoad2(string_descriptor, src), dest);
                    } else {
                        lfortran_str_copy(dest, src,
                            ASRUtils::get_string_type(asr_dest_type), src_str_type,
                            ASRUtils::is_allocatable(asr_dest_type));
                    }
                } else if (ASR::is_a<ASR::FunctionType_t>(*pointer_type->m_type)) {
                    // Pointer(FunctionType) has the same LLVM layout as FunctionType (fntype*),
                    // so use fntype* as load type (no extra getPointerTo()).
                    llvm::Type* fn_ptr_type = get_type_from_ttype_t_util(src_expr, pointer_type->m_type, module);
                    src = CreateLoad2(fn_ptr_type, src);
                    LLVM::CreateStore(*builder, src, dest);
                } else if (ASR::is_a<ASR::Array_t>(*pointer_type->m_type) &&
                           ASRUtils::is_array_physically_descriptor(pointer_type->m_type)) {
                    // DescriptorArray is stored inline in structs/variables, so
                    // src and dest are already %array* descriptor pointers.
                    llvm::Type* descr_type = get_type_from_ttype_t_util(
                        src_expr, pointer_type->m_type, module);
                    llvm::Value* src_descr = src;
                    llvm::Value* dest_descr = dest;
                    // The data of a polymorphic pointer array descriptor is a
                    // {vptr, data*} wrapper owned by the pointer, so the
                    // destination keeps (or gets) a wrapper of its own.
                    const bool class_elem = ASRUtils::is_class_type(
                        ASRUtils::extract_type(pointer_type->m_type));
                    llvm::Type* wrapper_type = nullptr;
                    if (class_elem) {
                        wrapper_type = get_el_type(src_expr,
                            ASRUtils::extract_type(pointer_type->m_type), module);
                    }
                    // A character array keeps its own string descriptor too.
                    const bool char_elem = ASRUtils::is_character(*pointer_type->m_type);
                    llvm::Type* str_desc_type = nullptr;
                    if (char_elem) {
                        str_desc_type = get_type_from_ttype_t_util(src_expr,
                            ASRUtils::extract_type(pointer_type->m_type), module);
                    }
                    // Guard against NULL src_descr (e.g. from zero-padded
                    // BitCast / transfer of a shorter or zeroed buffer) or
                    // NULL dest_descr.
                    create_if_else(builder->CreateIsNotNull(dest_descr), [&]() {
                        create_if_else(builder->CreateIsNull(src_descr), [&]() {
                            llvm::Value* dest_data = create_gep2(descr_type, dest_descr, 0);
                            if (char_elem) {
                                llvm::Value* dest_str_desc = CreateLoad2(
                                    str_desc_type->getPointerTo(), dest_data);
                                create_if_else(builder->CreateIsNotNull(dest_str_desc), [&]() {
                                    llvm::Value* char_data_ptr = create_gep2(
                                        str_desc_type, dest_str_desc, 0);
                                    builder->CreateStore(
                                        llvm::ConstantPointerNull::get(i8_ptr),
                                        char_data_ptr);
                                }, []() {});
                            } else if (class_elem) {
                                llvm::Value* dest_wrapper = CreateLoad2(
                                    wrapper_type->getPointerTo(), dest_data);
                                lfortran_free_nocheck(dest_wrapper);
                                builder->CreateStore(
                                    llvm::ConstantPointerNull::get(wrapper_type->getPointerTo()),
                                    dest_data);
                            } else {
                                llvm::Type* data_ptr_ty =
                                    llvm::cast<llvm::StructType>(descr_type)->getElementType(0);
                                builder->CreateStore(
                                    llvm::Constant::getNullValue(data_ptr_ty),
                                    dest_data);
                            }
                        }, [&]() {
                            llvm::Value* dest_wrapper = nullptr;
                            if (class_elem) {
                                dest_wrapper = CreateLoad2(wrapper_type->getPointerTo(),
                                    create_gep2(descr_type, dest_descr, 0));
                            }
                            llvm::Value* dest_str_desc = nullptr;
                            if (char_elem) {
                                dest_str_desc = CreateLoad2(str_desc_type->getPointerTo(),
                                    create_gep2(descr_type, dest_descr, 0));
                            }
                            llvm::DataLayout data_layout(module->getDataLayout());
                            uint64_t descr_size = data_layout.getTypeAllocSize(descr_type);
                            llvm::Value* size_val = llvm::ConstantInt::get(
                                context, llvm::APInt(64, descr_size));
                            builder->CreateMemCpy(dest_descr, llvm::MaybeAlign(),
                                                  src_descr, llvm::MaybeAlign(), size_val);
                            if (char_elem) {
                                llvm::Value* dest_data = create_gep2(descr_type, dest_descr, 0);
                                llvm::Value* src_str_desc = CreateLoad2(str_desc_type->getPointerTo(), dest_data);
                                builder->CreateStore(dest_str_desc, dest_data);
                                copy_to_own_string_descriptor(descr_type, dest_descr, str_desc_type, src_str_desc);
                            }
                            if (class_elem) {
                                llvm::Value* dest_data = create_gep2(descr_type, dest_descr, 0);
                                llvm::Value* src_wrapper = CreateLoad2(
                                    wrapper_type->getPointerTo(), dest_data);
                                create_if_else(builder->CreateIsNull(src_wrapper), [&]() {
                                    lfortran_free_nocheck(dest_wrapper);
                                }, [&]() {
                                    llvm::Value* wrapper = reuse_or_alloc_class_array_wrapper(
                                        dest_wrapper, wrapper_type);
                                    builder->CreateStore(CreateLoad2(wrapper_type, src_wrapper),
                                        wrapper);
                                    builder->CreateStore(wrapper, dest_data);
                                });
                            }
                        });
                    }, []() {});
                } else if (ASRUtils::is_class_type(pointer_type->m_type) &&
                           !ASRUtils::is_array(pointer_type->m_type)) {
                    // dest gets the same target and dynamic type without
                    // sharing src's class wrapper.
                    llvm::Type* wrapper_type = get_type_from_ttype_t_util(
                        src_expr, pointer_type->m_type, module);
                    copy_class_pointer_wrapper(
                        CreateLoad2(wrapper_type->getPointerTo(), src), dest, wrapper_type);
                } else {
                    src = CreateLoad2(get_type_from_ttype_t_util(src_expr, pointer_type->m_type, module)->getPointerTo(), src);
                    LLVM::CreateStore(*builder, src, dest);
                }
                break ;
            }
            case ASR::ttypeType::Dict: {
                ASR::Dict_t* dict_type = ASR::down_cast<ASR::Dict_t>(asr_src_type);
                set_dict_api(dict_type);
                dict_api->dict_deepcopy(src_expr, src, dest, dict_type, module);
                break ;
            }
            default: {
                throw LCompilersException("LLVMUtils::deepcopy isn't implemented for " +
                                          ASRUtils::type_to_str_fortran_expr(asr_src_type, src_expr));
            }
        }
    }

    void LLVMUtils::copy_class_pointer_wrapper(llvm::Value* src_wrapper, llvm::Value* dest,
            llvm::Type* wrapper_type) {
        create_if_else(builder->CreateIsNull(src_wrapper), [&]() {
            lfortran_free(CreateLoad2(wrapper_type->getPointerTo(), dest));
            builder->CreateStore(llvm::ConstantPointerNull::get(
                wrapper_type->getPointerTo()), dest);
        }, [&]() {
            create_if_else(builder->CreateIsNull(
                    CreateLoad2(wrapper_type->getPointerTo(), dest)), [&]() {
                builder->CreateStore(alloc_zeroed_type(wrapper_type), dest);
            }, []() {});
            builder->CreateStore(CreateLoad2(wrapper_type, src_wrapper),
                CreateLoad2(wrapper_type->getPointerTo(), dest));
        });
    }

    bool LLVMUtils::visit_class_pointer_components(ASR::Struct_t* struct_sym, llvm::Value* ptr,
            llvm::Module* module, const std::function<void(llvm::Value*, llvm::Type*)>& fn) {
        llvm::Type* struct_type = getStructType(struct_sym, module);
        std::string key = get_type_key(struct_sym);
        bool found = false;
        if (struct_sym->m_parent) {
            found = visit_class_pointer_components(ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(struct_sym->m_parent)),
                ptr ? create_gep2(struct_type, ptr, 0) : nullptr, module, fn);
        }
        for (size_t i = 0; i < struct_sym->n_members; i++) {
            ASR::symbol_t* mem_sym = struct_sym->m_symtab->get_symbol(struct_sym->m_members[i]);
            if (!ASR::is_a<ASR::Variable_t>(*mem_sym)) continue;
            ASR::Variable_t* mem_var = ASR::down_cast<ASR::Variable_t>(mem_sym);
            ASR::ttype_t* mem_type = mem_var->m_type;
            if (ASRUtils::is_allocatable(mem_type) || mem_var->m_type_declaration == nullptr ||
                    !ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(mem_type))) {
                continue;
            }
            ASR::Struct_t* mem_struct = ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(mem_var->m_type_declaration));
            auto mem_ptr = [&]() {
                return create_gep2(struct_type, ptr, name2memidx[key][mem_var->m_name]);
            };
            if (ASRUtils::is_pointer(mem_type)) {
                ASR::ttype_t* target_type = ASRUtils::type_get_past_pointer(mem_type);
                if (ASRUtils::is_class_type(target_type) && !ASRUtils::is_array(target_type)) {
                    found = true;
                    if (ptr) {
                        fn(mem_ptr(), get_type_from_ttype_t_util(target_type,
                            mem_var->m_type_declaration, module));
                    }
                }
            } else if (ASRUtils::is_class_type(ASRUtils::extract_type(mem_type))) {
                continue;
            } else if (!ASRUtils::is_array(mem_type)) {
                found = visit_class_pointer_components(mem_struct,
                    ptr ? mem_ptr() : nullptr, module, fn) || found;
            } else if (ASRUtils::extract_physical_type(mem_type) ==
                        ASR::array_physical_typeType::FixedSizeArray &&
                    visit_class_pointer_components(mem_struct, nullptr, module, fn)) {
                found = true;
                if (!ptr) continue;
                llvm::Type* arr_type = name2dertype[key]->getElementType(
                    name2memidx[key][mem_var->m_name]);
                llvm::Value* arr_ptr = mem_ptr();
                llvm::Type* idx_type = llvm::Type::getInt64Ty(context);
                llvm::Value* idx = CreateAlloca(idx_type, nullptr, "class_ptr_comp_idx");
                builder->CreateStore(llvm::ConstantInt::get(idx_type, 0), idx);
                llvm::Value* size = llvm::ConstantInt::get(idx_type,
                    ASRUtils::get_fixed_size_of_array(mem_type));
                create_loop("class_ptr_comp_elems", [&]() {
                    return builder->CreateICmpSLT(CreateLoad2(idx_type, idx), size);
                }, [&]() {
                    llvm::Value* i_val = CreateLoad2(idx_type, idx);
                    visit_class_pointer_components(mem_struct,
                        create_gep2(arr_type, arr_ptr, i_val), module, fn);
                    builder->CreateStore(builder->CreateAdd(i_val,
                        llvm::ConstantInt::get(idx_type, 1)), idx);
                });
            }
        }
        return found;
    }

    llvm::Value* LLVMUtils::convert_kind(llvm::Value* val, llvm::Type* target_type){
        LCOMPILERS_ASSERT(val && target_type)
        LCOMPILERS_ASSERT(
            (val->getType()->isIntegerTy() && target_type->isIntegerTy()) ||
            (val->getType()->isFloatingPointTy() && target_type->isFloatingPointTy()));

        if(val->getType()->getPrimitiveSizeInBits() == target_type->getPrimitiveSizeInBits()){
            return val;
        } else if(val->getType()->getPrimitiveSizeInBits() > target_type->getPrimitiveSizeInBits()){
            return val->getType()->isIntegerTy() ?
                builder->CreateTrunc(val, target_type) : builder->CreateFPTrunc(val, target_type);
        } else {
            return val->getType()->isIntegerTy() ?
                builder->CreateSExt(val, target_type): builder->CreateFPExt(val, target_type);
        }
    }

    LLVMList::LLVMList(llvm::LLVMContext& context_,
        LLVMUtils* llvm_utils_,
        llvm::IRBuilder<>* builder_):
        context(context_),
        llvm_utils(std::move(llvm_utils_)),
        builder(std::move(builder_)) {}
    
    LLVMStruct::LLVMStruct(llvm::LLVMContext& context_,
        LLVMUtils* llvm_utils_,
        llvm::IRBuilder<>* builder_, 
        std::map<uint64_t, llvm::Function*>& llvm_symtab_fn_,
        std::function<void(ASR::Struct_t*, llvm::Value*, ASR::ttype_t*, bool)> allocate_arr_mem_struct,
        LLVMFinalize &finalizer_instnace_):
        context(context_),
        llvm_utils(std::move(llvm_utils_)),
        builder(std::move(builder_)),
        llvm_symtab_fn(llvm_symtab_fn_), 
        allocate_struct_array_members(allocate_arr_mem_struct),
        finalizer_instnace(finalizer_instnace_)
        {}

    LLVMDictInterface::LLVMDictInterface(llvm::LLVMContext& context_,
        LLVMUtils* llvm_utils_,
        llvm::IRBuilder<>* builder_):
        context(context_),
        llvm_utils(std::move(llvm_utils_)),
        builder(std::move(builder_)),
        pos_ptr(nullptr), is_key_matching_var(nullptr),
        idx_ptr(nullptr), hash_iter(nullptr),
        hash_value(nullptr), polynomial_powers(nullptr),
        chain_itr(nullptr), chain_itr_prev(nullptr),
        old_capacity(nullptr), old_key_value_pairs(nullptr),
        old_key_mask(nullptr), is_dict_present_(false) {
    }

    LLVMDict::LLVMDict(llvm::LLVMContext& context_,
        LLVMUtils* llvm_utils_,
        llvm::IRBuilder<>* builder_):
        LLVMDictInterface(context_, llvm_utils_, builder_) {
    }

    LLVMDictSeparateChaining::LLVMDictSeparateChaining(
        llvm::LLVMContext& context_,
        LLVMUtils* llvm_utils_,
        llvm::IRBuilder<>* builder_):
        LLVMDictInterface(context_, llvm_utils_, builder_) {
    }

    LLVMDictOptimizedLinearProbing::LLVMDictOptimizedLinearProbing(
        llvm::LLVMContext& context_,
        LLVMUtils* llvm_utils_,
        llvm::IRBuilder<>* builder_):
        LLVMDict(context_, llvm_utils_, builder_) {
        }

    llvm::Type* LLVMList::get_list_type(llvm::Type* el_type, std::string& type_code,
                                        int32_t type_size) {
        if( typecode2listtype.find(type_code) != typecode2listtype.end() ) {
            return std::get<0>(typecode2listtype[type_code]);
        }
        std::vector<llvm::Type*> list_type_vec = {llvm::Type::getInt32Ty(context),
                                                  llvm::Type::getInt32Ty(context),
                                                  el_type->getPointerTo()};
        llvm::StructType* list_desc = llvm::StructType::create(context, list_type_vec, "list");
        typecode2listtype[type_code] = std::make_tuple(list_desc, type_size, el_type);
        return list_desc;
    }

    llvm::Type* LLVMDict::get_dict_type(std::string key_type_code, std::string value_type_code,
        int32_t key_type_size, int32_t value_type_size,
        llvm::Type* key_type, llvm::Type* value_type) {
        is_dict_present_ = true;
        std::pair<std::string, std::string> llvm_key = std::make_pair(key_type_code, value_type_code);
        if( typecode2dicttype.find(llvm_key) != typecode2dicttype.end() ) {
            return std::get<0>(typecode2dicttype[llvm_key]);
        }

        llvm::Type* key_list_type = llvm_utils->list_api->get_list_type(key_type,
                                        key_type_code, key_type_size);
        llvm::Type* value_list_type = llvm_utils->list_api->get_list_type(value_type,
                                        value_type_code, value_type_size);
        std::vector<llvm::Type*> dict_type_vec = {llvm::Type::getInt32Ty(context),
                                                  key_list_type, value_list_type,
                                                  llvm::Type::getInt8Ty(context)->getPointerTo()};
        llvm::Type* dict_desc = llvm::StructType::create(context, dict_type_vec, "dict");
        typecode2dicttype[llvm_key] = std::make_tuple(dict_desc,
                                        std::make_pair(key_type_size, value_type_size),
                                        std::make_pair(key_type, value_type));
        return dict_desc;
    }

    llvm::Type* LLVMDictSeparateChaining::get_key_value_pair_type(
        std::string key_type_code, std::string value_type_code) {
        std::pair<std::string, std::string> llvm_key = std::make_pair(key_type_code, value_type_code);
        return typecode2kvstruct[llvm_key];
    }

    llvm::Type* LLVMDictSeparateChaining::get_key_value_pair_type(
        ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type) {
        std::string key_type_code = ASRUtils::get_type_code(key_asr_type);
        std::string value_type_code = ASRUtils::get_type_code(value_asr_type);
        return get_key_value_pair_type(key_type_code, value_type_code);
    }

    llvm::Type* LLVMDictSeparateChaining::get_dict_type(
        std::string key_type_code, std::string value_type_code,
        int32_t key_type_size, int32_t value_type_size,
        llvm::Type* key_type, llvm::Type* value_type) {
        is_dict_present_ = true;
        std::pair<std::string, std::string> llvm_key = std::make_pair(key_type_code, value_type_code);
        if( typecode2dicttype.find(llvm_key) != typecode2dicttype.end() ) {
            return std::get<0>(typecode2dicttype[llvm_key]);
        }

        std::vector<llvm::Type*> key_value_vec = {key_type, value_type,
                                                  llvm::Type::getInt8Ty(context)->getPointerTo()};
        llvm::Type* key_value_pair = llvm::StructType::create(context, key_value_vec, "key_value");
        std::vector<llvm::Type*> dict_type_vec = {llvm::Type::getInt32Ty(context),
                                                  llvm::Type::getInt32Ty(context),
                                                  llvm::Type::getInt32Ty(context),
                                                  key_value_pair->getPointerTo(),
                                                  llvm::Type::getInt8Ty(context)->getPointerTo(),
                                                  llvm::Type::getInt1Ty(context)};
        llvm::Type* dict_desc = llvm::StructType::create(context, dict_type_vec, "dict");
        typecode2dicttype[llvm_key] = std::make_tuple(dict_desc,
                                        std::make_pair(key_type_size, value_type_size),
                                        std::make_pair(key_type, value_type));
        typecode2kvstruct[llvm_key] = key_value_pair;
        return dict_desc;
    }

    llvm::Value* LLVMList::get_pointer_to_list_data_using_type(llvm::Type* list_type, llvm::Value* list) {
        return llvm_utils->create_gep2(list_type, list, 2);
    }

    llvm::Value* LLVMList::get_pointer_to_current_end_point_using_type(llvm::Type* list_type, llvm::Value* list) {
        return llvm_utils->create_gep2(list_type, list, 0);
    }

    llvm::Value* LLVMList::get_pointer_to_current_capacity_using_type(llvm::Type* list_type, llvm::Value* list) {
        return llvm_utils->create_gep2(list_type, list, 1);
    }

    void LLVMList::list_init(std::string& type_code, llvm::Value* list,
                   llvm::Module* module, int32_t initial_capacity, int32_t n) {
        if( typecode2listtype.find(type_code) == typecode2listtype.end() ) {
            throw LCompilersException("list for " + type_code + " not declared yet.");
        }
        int32_t type_size = std::get<1>(typecode2listtype[type_code]);
        llvm::Value* arg_size = llvm::ConstantInt::get(context,
                                    llvm::APInt(32, type_size * initial_capacity));

        llvm::Value* list_data = LLVM::lfortran_malloc(context, *module, *builder,
                                                       arg_size);
        builder->CreateMemSet(list_data, llvm::ConstantInt::get(context, llvm::APInt(8, 0)), arg_size, llvm::MaybeAlign());
        llvm::Type* el_type = std::get<2>(typecode2listtype[type_code]);
        llvm::Type* list_type= std::get<0>(typecode2listtype[type_code]);

        list_data = builder->CreateBitCast(list_data, el_type->getPointerTo());
        llvm::Value* list_data_ptr = get_pointer_to_list_data_using_type(list_type, list);
        builder->CreateStore(list_data, list_data_ptr);
        llvm::Value* current_end_point = llvm::ConstantInt::get(context, llvm::APInt(32, n));
        llvm::Value* current_capacity = llvm::ConstantInt::get(context, llvm::APInt(32, initial_capacity));
        builder->CreateStore(current_end_point, get_pointer_to_current_end_point_using_type(list_type, list));
        builder->CreateStore(current_capacity, get_pointer_to_current_capacity_using_type(list_type, list));
    }

    void LLVMList::list_init(std::string& type_code, llvm::Value* list,
                             llvm::Module* module, llvm::Value* initial_capacity,
                             llvm::Value* n) {
        if( typecode2listtype.find(type_code) == typecode2listtype.end() ) {
            throw LCompilersException("list for " + type_code + " not declared yet.");
        }
        int32_t type_size = std::get<1>(typecode2listtype[type_code]);
        llvm::Type* list_type = std::get<0>(typecode2listtype[type_code]);
        llvm::Value* llvm_type_size = llvm::ConstantInt::get(context, llvm::APInt(32, type_size));
        llvm::Value* arg_size = builder->CreateMul(llvm_type_size, initial_capacity);
        llvm::Value* list_data = LLVM::lfortran_malloc(context, *module, *builder, arg_size);
        builder->CreateMemSet(list_data, llvm::ConstantInt::get(context, llvm::APInt(8, 0)), arg_size, llvm::MaybeAlign());

        llvm::Type* el_type = std::get<2>(typecode2listtype[type_code]);
        list_data = builder->CreateBitCast(list_data, el_type->getPointerTo());
        llvm::Value* list_data_ptr = get_pointer_to_list_data_using_type(list_type, list);
        builder->CreateStore(list_data, list_data_ptr);
        builder->CreateStore(n, get_pointer_to_current_end_point_using_type(list_type, list));
        builder->CreateStore(initial_capacity, get_pointer_to_current_capacity_using_type(list_type, list));
    }

    llvm::Value* LLVMDict::get_key_list(llvm::Type* type, llvm::Value* dict) {
        return llvm_utils->create_gep2(type, dict, 1);
    }

    llvm::Value* LLVMDictSeparateChaining::get_pointer_to_key_value_pairs_using_type(ASR::ttype_t* key_type,
                                                ASR::ttype_t* value_type, llvm::Value* dict) {
        return llvm_utils->create_gep2(
            get_dict_type(ASRUtils::get_type_code(key_type), ASRUtils::get_type_code(value_type),
                          0, 0, nullptr, nullptr), dict, 3);
    }

    llvm::Value* LLVMDictSeparateChaining::get_key_list(llvm::Type* /*type*/, llvm::Value* /*dict*/) {
        return nullptr;
    }

    llvm::Value* LLVMDict::get_value_list(llvm::Type* type, llvm::Value* dict) {
        return llvm_utils->create_gep2(type, dict, 2);
    }

    llvm::Value* LLVMDictSeparateChaining::get_value_list(llvm::Type* /*type*/, llvm::Value* /*dict*/) {
        return nullptr;
    }

    llvm::Value* LLVMDict::get_pointer_to_occupancy(llvm::Type* type, llvm::Value* dict) {
        return llvm_utils->create_gep2(type, dict, 0);
    }

    llvm::Value* LLVMDict::get_pointer_to_occupancy_using_type(ASR::ttype_t* key_type, ASR::ttype_t* value_type, llvm::Value* dict) {
        return llvm_utils->create_gep2(
                get_dict_type(ASRUtils::get_type_code(key_type), ASRUtils::get_type_code(value_type),
                         0, 0, nullptr, nullptr), dict, 0);
    }

    llvm::Value* LLVMDictSeparateChaining::get_pointer_to_occupancy(llvm::Type* type, llvm::Value* dict) {
        return llvm_utils->create_gep2(type, dict, 0);
    }

    llvm::Value* LLVMDictSeparateChaining::get_pointer_to_occupancy_using_type(
                            ASR::ttype_t* key_type, ASR::ttype_t* value_type, llvm::Value* dict) {
        return llvm_utils->create_gep2(
                      get_dict_type(ASRUtils::get_type_code(key_type), ASRUtils::get_type_code(value_type),
                                      0, 0, nullptr, nullptr), dict, 0);
    }

    llvm::Value* LLVMDictSeparateChaining::get_pointer_to_rehash_flag_using_type(
                            ASR::ttype_t* key_type, ASR::ttype_t* value_type, llvm::Value* dict) {
        return llvm_utils->create_gep2(
                      get_dict_type(ASRUtils::get_type_code(key_type), ASRUtils::get_type_code(value_type),
                                      0, 0, nullptr, nullptr), dict, 5);
    }

    llvm::Value* LLVMDictSeparateChaining::get_pointer_to_number_of_filled_buckets_using_type(
                            ASR::ttype_t* key_type, ASR::ttype_t* value_type, llvm::Value* dict) {
        return llvm_utils->create_gep2(
                      get_dict_type(ASRUtils::get_type_code(key_type), ASRUtils::get_type_code(value_type),
                                      0, 0, nullptr, nullptr), dict, 1);
    }

    llvm::Value* LLVMDict::get_pointer_to_capacity_using_type(ASR::ttype_t* key_type, ASR::ttype_t* value_type,
                              llvm::Value* dict) {
        std::string value_type_code = ASRUtils::get_type_code(value_type);
        std::string key_type_code = ASRUtils::get_type_code(key_type);
        llvm::Type* dict_type = get_dict_type(key_type_code, value_type_code, 0, 0, nullptr, nullptr);
        return llvm_utils->list_api->get_pointer_to_current_capacity_using_type(
                            llvm_utils->list_api->get_list_type(nullptr, value_type_code, 0),
                            get_value_list(dict_type, dict));
    }

    llvm::Value* LLVMDictSeparateChaining::get_pointer_to_capacity_using_type(ASR::ttype_t* key_type, ASR::ttype_t* value_type,
                              llvm::Value* dict){
        return llvm_utils->create_gep2(
                      get_dict_type(ASRUtils::get_type_code(key_type), ASRUtils::get_type_code(value_type),
                                      0, 0, nullptr, nullptr), dict, 2);
    }

    llvm::Value* LLVMDictSeparateChaining::get_pointer_to_capacity(llvm::Type* type, llvm::Value* dict) {
        return llvm_utils->create_gep2(type, dict, 2);
    }

    void LLVMDict::dict_init(ASR::Dict_t* dict_type, llvm::Value* dict, llvm::Module* module, size_t initial_capacity) {
        std::string key_type_code = ASRUtils::get_type_code(dict_type->m_key_type);
        std::string value_type_code = ASRUtils::get_type_code(dict_type->m_value_type);
        llvm::Type* dict_type_
            = get_dict_type(key_type_code, value_type_code, 0, 0, nullptr, nullptr);
        llvm::Value* n_ptr = get_pointer_to_occupancy(dict_type_, dict);
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                                           llvm::APInt(32, 0)), n_ptr);
        llvm::Value* key_list = get_key_list(dict_type_, dict);
        llvm::Value* value_list = get_value_list(dict_type_, dict);
        llvm_utils->list_api->list_init(key_type_code, key_list, module,
                                        checked_integer_cast<int32_t>(initial_capacity), checked_integer_cast<int32_t>(initial_capacity));
        llvm_utils->list_api->list_init(value_type_code, value_list, module,
                                        checked_integer_cast<int32_t>(initial_capacity), checked_integer_cast<int32_t>(initial_capacity));
        llvm::DataLayout data_layout(module->getDataLayout());
        size_t mask_size = data_layout.getTypeAllocSize(llvm::Type::getInt8Ty(context));
        llvm::Value* llvm_capacity = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                            llvm::APInt(32, initial_capacity));
        llvm::Value* llvm_mask_size = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                            llvm::APInt(32, mask_size));
        llvm::Value* key_mask = LLVM::lfortran_calloc(context, *module, *builder, llvm_capacity,
                                                      llvm_mask_size);
        LLVM::CreateStore(*builder, key_mask, get_pointer_to_keymask(dict_type->m_key_type, dict_type->m_value_type, dict));
    }

    void LLVMDictSeparateChaining::dict_init(ASR::Dict_t* dict_type,
        llvm::Value* dict, llvm::Module* module, size_t initial_capacity) {
        llvm::Value* llvm_capacity = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), llvm::APInt(32, initial_capacity));
        llvm::Value* rehash_flag_ptr = get_pointer_to_rehash_flag_using_type(dict_type->m_key_type, dict_type->m_value_type, dict);
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(llvm::Type::getInt1Ty(context), llvm::APInt(1, 1)), rehash_flag_ptr);
        dict_init_given_initial_capacity(dict_type->m_key_type, dict_type->m_value_type, dict, module, llvm_capacity);
    }

    void LLVMDictSeparateChaining::dict_init_given_initial_capacity(
                ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type, llvm::Value* dict,
                llvm::Module* module, llvm::Value* llvm_capacity) {
        std::string key_type_code = ASRUtils::get_type_code(key_asr_type);
        std::string value_type_code = ASRUtils::get_type_code(value_asr_type);
        llvm::Value* rehash_flag_ptr = get_pointer_to_rehash_flag_using_type(key_asr_type, value_asr_type, dict);
        llvm::Value* rehash_flag = llvm_utils->CreateLoad2(
            llvm::Type::getInt1Ty(context), rehash_flag_ptr);
        llvm::Value* llvm_zero = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), llvm::APInt(32, 0));
        llvm::Type* dict_type_ = get_dict_type(key_type_code, value_type_code, 0, 0, nullptr, nullptr);
        llvm::Value* occupancy_ptr = get_pointer_to_occupancy(dict_type_, dict);
        LLVM::CreateStore(*builder, llvm_zero, occupancy_ptr);
        llvm::Value* num_buckets_filled_ptr = get_pointer_to_number_of_filled_buckets_using_type(key_asr_type, value_asr_type, dict);
        LLVM::CreateStore(*builder, llvm_zero, num_buckets_filled_ptr);

        llvm::DataLayout data_layout(module->getDataLayout());
        llvm::Type* key_value_pair_type = get_key_value_pair_type(key_type_code, value_type_code);
        size_t key_value_type_size = data_layout.getTypeAllocSize(key_value_pair_type);
        llvm::Value* llvm_key_value_size = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), llvm::APInt(32, key_value_type_size));
        llvm::Value* key_value_ptr = LLVM::lfortran_calloc(context, *module, *builder, llvm_capacity, llvm_key_value_size);
        rehash_flag = builder->CreateAnd(rehash_flag,
                        builder->CreateICmpNE(key_value_ptr,
                        llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()))
                    );
        key_value_ptr = builder->CreateBitCast(key_value_ptr, key_value_pair_type->getPointerTo());
        LLVM::CreateStore(*builder, key_value_ptr, get_pointer_to_key_value_pairs_using_type(key_asr_type, value_asr_type, dict));

        size_t mask_size = data_layout.getTypeAllocSize(llvm::Type::getInt8Ty(context));
        llvm::Value* llvm_mask_size = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                            llvm::APInt(32, mask_size));
        llvm::Value* key_mask = LLVM::lfortran_calloc(context, *module, *builder, llvm_capacity,
                                                      llvm_mask_size);
        rehash_flag = builder->CreateAnd(rehash_flag,
                        builder->CreateICmpNE(key_mask,
                        llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()))
                    );
        LLVM::CreateStore(*builder, key_mask, get_pointer_to_keymask(key_asr_type, value_asr_type, dict));

        llvm::Value* capacity_ptr = get_pointer_to_capacity(dict_type_, dict);
        LLVM::CreateStore(*builder, llvm_capacity, capacity_ptr);
        LLVM::CreateStore(*builder, rehash_flag, rehash_flag_ptr);
    }

    void LLVMList::list_deepcopy(ASR::expr_t* src_expr, llvm::Value* src, llvm::Value* dest,
        ASR::List_t* list_type, llvm::Module* module) {
        list_deepcopy(src_expr, src, dest, list_type->m_type, module);
    }

    void LLVMList::list_deepcopy([[maybe_unused]] ASR::expr_t* src_expr, llvm::Value* src, llvm::Value* dest,
                                 ASR::ttype_t* element_type, llvm::Module* module) {
        LCOMPILERS_ASSERT(src->getType() == dest->getType());
        std::string src_type_code = ASRUtils::get_type_code(element_type);
        llvm::Type* list_type = get_list_type(nullptr, src_type_code, 0);

        llvm::Value* src_end_point = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
            get_pointer_to_current_end_point_using_type(list_type, src));
        llvm::Value* src_capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
            get_pointer_to_current_capacity_using_type(list_type, src));
        llvm::Value* dest_end_point_ptr = get_pointer_to_current_end_point_using_type(list_type, dest);
        llvm::Value* dest_capacity_ptr = get_pointer_to_current_capacity_using_type(list_type, dest);
        builder->CreateStore(src_end_point, dest_end_point_ptr);
        builder->CreateStore(src_capacity, dest_capacity_ptr);
        llvm::Type* el_type = std::get<2>(typecode2listtype[src_type_code]);
        llvm::Value* src_data = llvm_utils->CreateLoad2(el_type->getPointerTo(), get_pointer_to_list_data_using_type(list_type, src));
        int32_t type_size = std::get<1>(typecode2listtype[src_type_code]);
        llvm::Value* arg_size = builder->CreateMul(llvm::ConstantInt::get(context,
                                                   llvm::APInt(32, type_size)), src_capacity);
        llvm::Value* copy_data = LLVM::lfortran_malloc(context, *module, *builder,
                                                       arg_size);
        builder->CreateMemSet(copy_data, llvm::ConstantInt::get(context, llvm::APInt(8, 0)), arg_size, llvm::MaybeAlign());
        copy_data = builder->CreateBitCast(copy_data, el_type->getPointerTo());

        // We consider the case when the element type of a list is defined by a struct
        // which may also contain non-trivial structs (such as in case of list[list[f64]],
        // list[tuple[f64]]). We need to make sure that all the data inside those structs
        // is deepcopied and not just the address of the first element of those structs.
        // Hence we dive deeper into the lowest level of nested types and deepcopy everything
        // properly. If we don't consider this case then the data only from first level of nested types
        // will be deep copied and rest will be shallow copied. The importance of this case
        // can be figured out by goind through, integration_tests/test_list_06.py and
        // integration_tests/test_list_07.py.
        if( LLVM::is_llvm_struct(element_type) || ASRUtils::is_allocatable_descriptor_string(element_type) ) {
            builder->CreateStore(copy_data, get_pointer_to_list_data_using_type(list_type, dest));
            // TODO: Should be created outside the user loop and not here.
            // LLVMList should treat them as data members and create them
            // only if they are NULL
            llvm::AllocaInst *pos_ptr = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
            LLVM::CreateStore(*builder, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                                               llvm::APInt(32, 0)), pos_ptr);

            llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
            llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
            llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

            // head
            llvm_utils->start_new_block(loophead);
            {
                llvm::Value *cond = builder->CreateICmpSGT(
                                            src_end_point,
                                            llvm_utils->CreateLoad2(
                                                llvm::Type::getInt32Ty(context), pos_ptr));
                builder->CreateCondBr(cond, loopbody, loopend);
            }

            // body
            llvm_utils->start_new_block(loopbody);
            {
                llvm::Value* pos = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr);
                llvm::Value* srci = read_item_using_ttype(element_type, src, pos, false, module, true);
                llvm::Value* desti = read_item_using_ttype(element_type, dest, pos, false, module, true);
                llvm_utils->deepcopy(nullptr, srci, desti, element_type, element_type, module);
                llvm::Value* tmp = builder->CreateAdd(
                            pos,
                            llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
                LLVM::CreateStore(*builder, tmp, pos_ptr);
            }

            builder->CreateBr(loophead);

            // end
            llvm_utils->start_new_block(loopend);
        } else {
            builder->CreateMemCpy(copy_data, llvm::MaybeAlign(), src_data,
                                  llvm::MaybeAlign(), arg_size);
            builder->CreateStore(copy_data, get_pointer_to_list_data_using_type(list_type, dest));
        }
    }

    void LLVMDict::dict_deepcopy(ASR::expr_t* src_expr, llvm::Value* src, llvm::Value* dest,
                                 ASR::Dict_t* dict_type, llvm::Module* module) {
        LCOMPILERS_ASSERT(src->getType() == dest->getType());
        llvm::Type* dict_Type_ = get_dict_type(ASRUtils::get_type_code(dict_type->m_key_type), ASRUtils::get_type_code(dict_type->m_value_type), 0, 0, nullptr, nullptr);        
        llvm::Value* src_occupancy = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_occupancy(dict_Type_, src));
        llvm::Value* dest_occupancy_ptr = get_pointer_to_occupancy(dict_Type_, dest);
        LLVM::CreateStore(*builder, src_occupancy, dest_occupancy_ptr);
        llvm::Value* src_key_list = get_key_list(dict_Type_, src);
        llvm::Value* dest_key_list = get_key_list(dict_Type_,dest);
        llvm_utils->list_api->list_deepcopy(src_expr, src_key_list, dest_key_list,
                                            dict_type->m_key_type, module);

        llvm::Value* src_value_list = get_value_list(dict_Type_, src);
        llvm::Value* dest_value_list = get_value_list(dict_Type_, dest);
        llvm_utils->list_api->list_deepcopy(src_expr, src_value_list, dest_value_list,
                                            dict_type->m_value_type, module);

        llvm::Value* src_key_mask = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(),
            get_pointer_to_keymask(dict_type->m_key_type, dict_type->m_value_type, src));
        llvm::Value* dest_key_mask_ptr = get_pointer_to_keymask(dict_type->m_key_type, dict_type->m_value_type, dest);
        llvm::DataLayout data_layout(module->getDataLayout());
        size_t mask_size = data_layout.getTypeAllocSize(llvm::Type::getInt8Ty(context));
        llvm::Value* llvm_mask_size = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                            llvm::APInt(32, mask_size));
        llvm::Value* src_capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                              get_pointer_to_capacity_using_type(
                                                            dict_type->m_key_type,
                                                            dict_type->m_value_type,
                                                            src));
        llvm::Value* dest_key_mask = LLVM::lfortran_calloc(context, *module, *builder, src_capacity,
                                                      llvm_mask_size);
        builder->CreateMemCpy(dest_key_mask, llvm::MaybeAlign(), src_key_mask,
                              llvm::MaybeAlign(), builder->CreateMul(src_capacity, llvm_mask_size));
        LLVM::CreateStore(*builder, dest_key_mask, dest_key_mask_ptr);
    }

    void LLVMDict::free_data(ASR::Dict_t* dict_type, llvm::Value* dict, llvm::Module* /*module*/) {
        std::string key_type_code = ASRUtils::get_type_code(dict_type->m_key_type);
        std::string value_type_code = ASRUtils::get_type_code(dict_type->m_value_type);
        llvm::Type* dict_type_ = get_dict_type(key_type_code, value_type_code, 0, 0, nullptr, nullptr);

        // Free key_list data
        llvm::Value* key_list = get_key_list(dict_type_, dict);
        llvm_utils->list_api->free_data_using_type(key_type_code, key_list, nullptr);

        // Free value_list data
        llvm::Value* value_list = get_value_list(dict_type_, dict);
        llvm_utils->list_api->free_data_using_type(value_type_code, value_list, nullptr);

        // Free key_mask
        llvm::Value* key_mask = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context)->getPointerTo(),
            get_pointer_to_keymask(dict_type->m_key_type, dict_type->m_value_type, dict));
        llvm_utils->lfortran_free(key_mask);
    }

    void LLVMDictSeparateChaining::deepcopy_key_value_pair_linked_list(ASR::expr_t* src_expr,
        llvm::Value* srci, llvm::Value* desti, llvm::Value* dest_key_value_pairs,
        ASR::Dict_t* dict_type, llvm::Module* module) {
        src_itr = llvm_utils->CreateAlloca(llvm::Type::getInt8Ty(context)->getPointerTo());
        dest_itr = llvm_utils->CreateAlloca(llvm::Type::getInt8Ty(context)->getPointerTo());
        llvm::Type* key_value_pair_type = get_key_value_pair_type(dict_type->m_key_type, dict_type->m_value_type)->getPointerTo();
        LLVM::CreateStore(*builder,
            builder->CreateBitCast(srci, llvm::Type::getInt8Ty(context)->getPointerTo()),
            src_itr);
        LLVM::CreateStore(*builder,
            builder->CreateBitCast(desti, llvm::Type::getInt8Ty(context)->getPointerTo()),
            dest_itr);
        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");
        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value *cond = builder->CreateICmpNE(
                llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), src_itr),
                llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo())
            );
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* curr_src = builder->CreateBitCast(llvm_utils->CreateLoad2(
                llvm::Type::getInt8Ty(context)->getPointerTo(), src_itr),
                key_value_pair_type);
            llvm::Value* curr_dest = builder->CreateBitCast(llvm_utils->CreateLoad2(
                llvm::Type::getInt8Ty(context)->getPointerTo(), dest_itr),
                key_value_pair_type);
            std::pair<std::string, std::string> llvm_key = std::make_pair(
                ASRUtils::get_type_code(dict_type->m_key_type),
                ASRUtils::get_type_code(dict_type->m_value_type));
            llvm::Type* key_type = std::get<2>(typecode2dicttype[llvm_key]).first;
            llvm::Type* value_type = std::get<2>(typecode2dicttype[llvm_key]).second;
            llvm::Type* key_value_pair = typecode2kvstruct[llvm_key];

            llvm::Value* src_key_ptr = llvm_utils->create_gep2(key_value_pair, curr_src, 0);
            llvm::Value* src_value_ptr = llvm_utils->create_gep2(key_value_pair, curr_src, 1);
            llvm::Value *src_key = src_key_ptr, *src_value = src_value_ptr;
            if( !(LLVM::is_llvm_struct(dict_type->m_key_type) ||
                    ASRUtils::is_allocatable_descriptor_string(dict_type->m_key_type)) ) {
                src_key = llvm_utils->CreateLoad2(key_type, src_key_ptr);
            }
            if( !(LLVM::is_llvm_struct(dict_type->m_value_type) ||
                    ASRUtils::is_allocatable_descriptor_string(dict_type->m_value_type)) ) {
                src_value = llvm_utils->CreateLoad2(value_type, src_value_ptr);
            }
            llvm::Value* dest_key_ptr = llvm_utils->create_gep2(key_value_pair, curr_dest, 0);
            llvm::Value* dest_value_ptr = llvm_utils->create_gep2(key_value_pair, curr_dest, 1);
            llvm_utils->deepcopy(src_expr, src_key, dest_key_ptr, dict_type->m_key_type, dict_type->m_key_type, module);
            llvm_utils->deepcopy(src_expr, src_value, dest_value_ptr, dict_type->m_value_type, dict_type->m_value_type, module);

            llvm::Value* src_next_ptr = llvm_utils->CreateLoad2(
                llvm::Type::getInt8Ty(context)->getPointerTo(), llvm_utils->create_gep2(
                   key_value_pair, curr_src, 2));
            llvm::Value* curr_dest_next_ptr = llvm_utils->create_gep2(
                key_value_pair, curr_dest, 2);
            LLVM::CreateStore(*builder, src_next_ptr, src_itr);
            llvm::Function *fn = builder->GetInsertBlock()->getParent();
            llvm::BasicBlock *thenBB = llvm::BasicBlock::Create(context, "then", fn);
            llvm::BasicBlock *elseBB = llvm::BasicBlock::Create(context, "else");
            llvm::BasicBlock *mergeBB = llvm::BasicBlock::Create(context, "ifcont");
            llvm::Value* src_next_exists = builder->CreateICmpNE(src_next_ptr,
                llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()));
            builder->CreateCondBr(src_next_exists, thenBB, elseBB);
            builder->SetInsertPoint(thenBB);
            {
                llvm::Value* next_idx = llvm_utils->CreateLoad2(
                    llvm::Type::getInt32Ty(context), next_ptr);
                llvm::Value* dest_next_ptr = llvm_utils->create_ptr_gep2(
                    key_value_pair, dest_key_value_pairs, next_idx);
                dest_next_ptr = builder->CreateBitCast(dest_next_ptr, llvm::Type::getInt8Ty(context)->getPointerTo());
                LLVM::CreateStore(*builder, dest_next_ptr, curr_dest_next_ptr);
                LLVM::CreateStore(*builder, dest_next_ptr, dest_itr);
                next_idx = builder->CreateAdd(next_idx, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                              llvm::APInt(32, 1)));
                LLVM::CreateStore(*builder, next_idx, next_ptr);
            }
            builder->CreateBr(mergeBB);
            llvm_utils->start_new_block(elseBB);
            {
                LLVM::CreateStore(*builder,
                    llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()),
                    curr_dest_next_ptr
                );
            }
            llvm_utils->start_new_block(mergeBB);
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);
    }

    void LLVMDictSeparateChaining::write_key_value_pair_linked_list(
        ASR::expr_t* dict_expr, llvm::Value* kv_ll, llvm::Value* dict, llvm::Value* capacity,
        ASR::ttype_t* m_key_type, ASR::ttype_t* m_value_type, llvm::Module* module) {
        src_itr = llvm_utils->CreateAlloca(llvm::Type::getInt8Ty(context)->getPointerTo());
        llvm::Type* key_value_pair_type = get_key_value_pair_type(m_key_type, m_value_type)->getPointerTo();
        LLVM::CreateStore(*builder,
            builder->CreateBitCast(kv_ll, llvm::Type::getInt8Ty(context)->getPointerTo()),
            src_itr);
        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");
        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value *cond = builder->CreateICmpNE(
                llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), src_itr),
                llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo())
            );
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* curr_src = builder->CreateBitCast(llvm_utils->CreateLoad2(
                llvm::Type::getInt8Ty(context)->getPointerTo(), src_itr),
                key_value_pair_type);
            std::pair<std::string, std::string> llvm_key = std::make_pair(
                ASRUtils::get_type_code(m_key_type),
                ASRUtils::get_type_code(m_value_type));
            llvm::Type* key_type = std::get<2>(typecode2dicttype[llvm_key]).first;
            llvm::Type* value_type = std::get<2>(typecode2dicttype[llvm_key]).second;
            llvm::Type* key_value_pair = typecode2kvstruct[llvm_key];

            llvm::Value* src_key_ptr = llvm_utils->create_gep2(key_value_pair, curr_src, 0);
            llvm::Value* src_value_ptr = llvm_utils->create_gep2(key_value_pair, curr_src, 1);
            llvm::Value *src_key = src_key_ptr, *src_value = src_value_ptr;
            if( !(LLVM::is_llvm_struct(m_key_type) || ASRUtils::is_allocatable_descriptor_string(m_key_type)) ) {
                src_key = llvm_utils->CreateLoad2(key_type, src_key_ptr);
            }
            if( !(LLVM::is_llvm_struct(m_value_type) || ASRUtils::is_allocatable_descriptor_string(m_value_type)) ) {
                src_value = llvm_utils->CreateLoad2(value_type, src_value_ptr);
            }
            llvm::Value* key_hash = get_key_hash(capacity, src_key, m_key_type, module);
            resolve_collision_for_write(
                dict_expr, dict, key_hash, src_key,
                src_value, module,
                m_key_type, m_value_type);

            llvm::Value* src_next_ptr = llvm_utils->CreateLoad2(
                llvm::Type::getInt8Ty(context)->getPointerTo(),
                llvm_utils->create_gep2(
                    key_value_pair,
                    curr_src, 2)
            );
            LLVM::CreateStore(*builder, src_next_ptr, src_itr);
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);
    }

    void LLVMDictSeparateChaining::dict_deepcopy(
        ASR::expr_t* src_expr,
        llvm::Value* src, llvm::Value* dest,
        ASR::Dict_t* dict_type, llvm::Module* module) {
        llvm::Value* src_occupancy = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_occupancy_using_type(
                dict_type->m_key_type, dict_type->m_value_type, src));
        llvm::Value* src_filled_buckets = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_number_of_filled_buckets_using_type(
                dict_type->m_key_type, dict_type->m_value_type, src));
        llvm::Value* src_capacity = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_capacity_using_type(
                dict_type->m_key_type, dict_type->m_value_type,src));
        llvm::Value* src_key_mask = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_keymask(dict_type->m_key_type, dict_type->m_value_type, src));
        llvm::Value* src_rehash_flag = llvm_utils->CreateLoad2(
            llvm::Type::getInt1Ty(context), get_pointer_to_rehash_flag_using_type(dict_type->m_key_type, dict_type->m_value_type, src));
        LLVM::CreateStore(*builder, src_occupancy, get_pointer_to_occupancy_using_type(dict_type->m_key_type, dict_type->m_value_type, dest));
        LLVM::CreateStore(*builder, src_filled_buckets, get_pointer_to_number_of_filled_buckets_using_type(
                dict_type->m_key_type, dict_type->m_value_type, dest));
        LLVM::CreateStore(*builder, src_capacity, get_pointer_to_capacity_using_type(
                dict_type->m_key_type, dict_type->m_value_type, dest));
        LLVM::CreateStore(*builder, src_rehash_flag, get_pointer_to_rehash_flag_using_type(
                dict_type->m_key_type, dict_type->m_value_type, dest));
        llvm::DataLayout data_layout(module->getDataLayout());
        size_t mask_size = data_layout.getTypeAllocSize(llvm::Type::getInt8Ty(context));
        llvm::Value* llvm_mask_size = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                            llvm::APInt(32, mask_size));
        llvm::Value* malloc_size = builder->CreateMul(src_capacity, llvm_mask_size);
        llvm::Value* dest_key_mask = LLVM::lfortran_malloc(context, *module, *builder, malloc_size);
        LLVM::CreateStore(*builder, dest_key_mask, get_pointer_to_keymask(dict_type->m_key_type, dict_type->m_value_type, dest));

        malloc_size = builder->CreateSub(src_occupancy, src_filled_buckets);
        malloc_size = builder->CreateAdd(src_capacity, malloc_size);
        size_t kv_struct_size = data_layout.getTypeAllocSize(get_key_value_pair_type(dict_type->m_key_type,
                                dict_type->m_value_type));
        llvm::Value* llvm_kv_struct_size = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), llvm::APInt(32, kv_struct_size));
        llvm::Value* dest_key_value_pairs = LLVM::lfortran_calloc(context, *module, *builder, malloc_size, llvm_kv_struct_size);
        dest_key_value_pairs = builder->CreateBitCast(
            dest_key_value_pairs,
            get_key_value_pair_type(dict_type->m_key_type, dict_type->m_value_type)->getPointerTo());
        copy_itr = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        next_ptr = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        llvm::Value* llvm_zero = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), llvm::APInt(32, 0));
        LLVM::CreateStore(*builder, llvm_zero, copy_itr);
        LLVM::CreateStore(*builder, src_capacity, next_ptr);

        llvm::Value* src_key_value_pairs = llvm_utils->CreateLoad2(
            get_key_value_pair_type(dict_type->m_key_type, dict_type->m_value_type)->getPointerTo(),
            get_pointer_to_key_value_pairs_using_type(dict_type->m_key_type, dict_type->m_value_type, src)
        );
        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value *cond = builder->CreateICmpSGT(
                                        src_capacity,
                                        llvm_utils->CreateLoad2(
                                            llvm::Type::getInt32Ty(context),
                                            copy_itr));
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* itr = llvm_utils->CreateLoad2(
                llvm::Type::getInt32Ty(context), copy_itr);
            llvm::Value* key_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context),
                llvm_utils->create_ptr_gep2(
                    llvm::Type::getInt8Ty(context), src_key_mask, itr));
            LLVM::CreateStore(*builder, key_mask_value,
                llvm_utils->create_ptr_gep2(
                    llvm::Type::getInt8Ty(context), dest_key_mask, itr));
            llvm::Value* is_key_set = builder->CreateICmpEQ(key_mask_value,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)));

            llvm_utils->create_if_else(is_key_set, [&]() {
                llvm::Value* srci = llvm_utils->create_ptr_gep2(
                    get_key_value_pair_type(dict_type->m_key_type, dict_type->m_value_type), src_key_value_pairs, itr);
                llvm::Value* desti = llvm_utils->create_ptr_gep2(
                    get_key_value_pair_type(dict_type->m_key_type, dict_type->m_value_type), dest_key_value_pairs, itr);
                deepcopy_key_value_pair_linked_list(src_expr, srci, desti, dest_key_value_pairs,
                    dict_type, module);
            }, [=]() {
            });
            llvm::Value* tmp = builder->CreateAdd(
                        itr,
                        llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
            LLVM::CreateStore(*builder, tmp, copy_itr);
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);
        LLVM::CreateStore(*builder, dest_key_value_pairs,
                          get_pointer_to_key_value_pairs_using_type(dict_type->m_key_type, dict_type->m_value_type, dest));
    }

    void LLVMDictSeparateChaining::free_data(ASR::Dict_t* dict_type, llvm::Value* dict, llvm::Module* /*module*/) {
        // SC layout: {i32 occupancy, i32 num_buckets_filled, i32 capacity,
        //             key_value_pair* key_value_pairs, i8* key_mask, i1 rehash_flag}

        bool key_needs_free = ASRUtils::is_allocatable_descriptor_string(dict_type->m_key_type);
        bool val_needs_free = ASRUtils::is_allocatable_descriptor_string(dict_type->m_value_type);

        if (key_needs_free || val_needs_free) {
            // Free individually heap-allocated string data inside entries
            // before freeing the backing arrays, to avoid leaking them.
            auto i32_type = llvm::Type::getInt32Ty(context);
            auto i8_type = llvm::Type::getInt8Ty(context);
            llvm::Type* kvp_type = get_key_value_pair_type(
                dict_type->m_key_type, dict_type->m_value_type);

            llvm::Value* capacity = llvm_utils->CreateLoad2(i32_type,
                get_pointer_to_capacity_using_type(
                    dict_type->m_key_type, dict_type->m_value_type, dict));
            llvm::Value* kvp_arr = llvm_utils->CreateLoad2(
                kvp_type->getPointerTo(),
                get_pointer_to_key_value_pairs_using_type(
                    dict_type->m_key_type, dict_type->m_value_type, dict));
            llvm::Value* mask = llvm_utils->CreateLoad2(
                llvm_utils->character_type,
                get_pointer_to_keymask(
                    dict_type->m_key_type, dict_type->m_value_type, dict));

            auto* iter = builder->CreateAlloca(i32_type, nullptr, "free_sc_i");
            builder->CreateStore(
                llvm::ConstantInt::get(i32_type, uint64_t(-1), true), iter);

            llvm_utils->create_loop("free_data_sc",
                [&]() -> llvm::Value* {
                    auto* loaded = builder->CreateLoad(i32_type, iter);
                    auto* next = builder->CreateAdd(loaded,
                        llvm::ConstantInt::get(i32_type, 1));
                    builder->CreateStore(next, iter);
                    return builder->CreateICmpSLT(next, capacity);
                },
                [&]() {
                    auto* idx = builder->CreateLoad(i32_type, iter);
                    auto* mask_val = llvm_utils->CreateLoad2(i8_type,
                        llvm_utils->create_ptr_gep2(i8_type, mask, idx));
                    auto* is_occupied = builder->CreateICmpEQ(mask_val,
                        llvm::ConstantInt::get(i8_type, 1));

                    llvm_utils->create_if_else(is_occupied, [&]() {
                        auto* entry = llvm_utils->create_ptr_gep2(
                            kvp_type, kvp_arr, idx);
                        if (key_needs_free) {
                            auto* key_desc = llvm_utils->create_gep2(
                                kvp_type, entry, 0);
                            auto* data_ptr = llvm_utils->CreateLoad2(
                                llvm_utils->character_type,
                                llvm_utils->create_gep2(
                                    llvm_utils->string_descriptor, key_desc, 0));
                            llvm_utils->lfortran_free(data_ptr);
                        }
                        if (val_needs_free) {
                            auto* val_desc = llvm_utils->create_gep2(
                                kvp_type, entry, 1);
                            auto* data_ptr = llvm_utils->CreateLoad2(
                                llvm_utils->character_type,
                                llvm_utils->create_gep2(
                                    llvm_utils->string_descriptor, val_desc, 0));
                            llvm_utils->lfortran_free(data_ptr);
                        }
                        // Walk chain nodes and free their string data
                        auto* chain_itr_var = builder->CreateAlloca(
                            llvm_utils->character_type, nullptr, "free_chain_itr");
                        builder->CreateStore(
                            llvm_utils->CreateLoad2(llvm_utils->character_type,
                                llvm_utils->create_gep2(kvp_type, entry, 2)),
                            chain_itr_var);
                        llvm_utils->create_loop("free_data_chain",
                            [&]() -> llvm::Value* {
                                return builder->CreateICmpNE(
                                    builder->CreateLoad(
                                        llvm_utils->character_type, chain_itr_var),
                                    llvm::ConstantPointerNull::get(
                                        llvm::cast<llvm::PointerType>(
                                            llvm_utils->character_type)));
                            },
                            [&]() {
                                auto* node_raw = builder->CreateLoad(
                                    llvm_utils->character_type, chain_itr_var);
                                auto* node = builder->CreateBitCast(
                                    node_raw, kvp_type->getPointerTo());
                                if (key_needs_free) {
                                    auto* kd = llvm_utils->create_gep2(
                                        kvp_type, node, 0);
                                    auto* dp = llvm_utils->CreateLoad2(
                                        llvm_utils->character_type,
                                        llvm_utils->create_gep2(
                                            llvm_utils->string_descriptor, kd, 0));
                                    llvm_utils->lfortran_free(dp);
                                }
                                if (val_needs_free) {
                                    auto* vd = llvm_utils->create_gep2(
                                        kvp_type, node, 1);
                                    auto* dp = llvm_utils->CreateLoad2(
                                        llvm_utils->character_type,
                                        llvm_utils->create_gep2(
                                            llvm_utils->string_descriptor, vd, 0));
                                    llvm_utils->lfortran_free(dp);
                                }
                                builder->CreateStore(
                                    llvm_utils->CreateLoad2(
                                        llvm_utils->character_type,
                                        llvm_utils->create_gep2(kvp_type, node, 2)),
                                    chain_itr_var);
                            });
                    }, [](){});
                });
        }

        // Free key_value_pairs
        llvm::Value* kvp = llvm_utils->CreateLoad2(
            get_key_value_pair_type(dict_type->m_key_type, dict_type->m_value_type)->getPointerTo(),
            get_pointer_to_key_value_pairs_using_type(dict_type->m_key_type, dict_type->m_value_type, dict));
        llvm_utils->lfortran_free(kvp);

        // Free key_mask
        llvm::Value* key_mask = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context)->getPointerTo(),
            get_pointer_to_keymask(dict_type->m_key_type, dict_type->m_value_type, dict));
        llvm_utils->lfortran_free(key_mask);
    }

    void LLVMList::check_index_within_bounds_using_type(llvm::Type* list_type, llvm::Value* list,
                                    llvm::Value* pos, llvm::Module* module) {
        llvm::Value* end_point = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_current_end_point_using_type(list_type, list));
        llvm::Value* zero = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                                   llvm::APInt(32, 0));

        llvm::Value* cond = builder->CreateOr(
                                builder->CreateICmpSGE(pos, end_point),
                                builder->CreateICmpSLT(pos, zero));
        llvm_utils->create_if_else(cond, [&]() {
            std::string index_error = "IndexError: %s%d%s%d\n",
            message1 = "List index is out of range. Index range is (0, ",
            message2 = "), but the given index is ";
            llvm::Value *fmt_ptr = LCompilers::create_global_string_ptr(context, *module, *builder, index_error);
            llvm::Value *fmt_ptr1 = LCompilers::create_global_string_ptr(context, *module, *builder, message1);
            llvm::Value *fmt_ptr2 = LCompilers::create_global_string_ptr(context, *module, *builder, message2);
            llvm::Value *end_minus_one = builder->CreateSub(end_point,
                llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
            print_error(context, *module, *builder, {fmt_ptr, fmt_ptr1,
                end_minus_one, fmt_ptr2, pos});
            int exit_code_int = 1;
            llvm::Value *exit_code = llvm::ConstantInt::get(context,
                    llvm::APInt(32, exit_code_int));
            exit(context, *module, *builder, exit_code);
        }, [=]() {
        });
    }

    void LLVMList::write_item(ASR::expr_t* expr, llvm::Value* list, llvm::Value* pos,
                              llvm::Value* item, ASR::ttype_t* asr_type,
                              bool enable_bounds_checking, llvm::Module* module) {
        std::string el_type_code = ASRUtils::get_type_code(asr_type);
        llvm::Type* list_type = llvm_utils->list_api->get_list_type(nullptr, el_type_code, 0);
        if( enable_bounds_checking ) {
            check_index_within_bounds_using_type(list_type, list, pos, module);
        }
        llvm::Type* t_ = llvm_utils->get_type_from_ttype_t_util(expr,
            ASRUtils::extract_type(asr_type), module);
        llvm::Value* list_data = llvm_utils->CreateLoad2(t_->getPointerTo(), get_pointer_to_list_data_using_type(list_type, list));
        llvm::Value* element_ptr = llvm_utils->create_ptr_gep2(t_, list_data, pos);
        llvm_utils->deepcopy(expr, item, element_ptr, asr_type, asr_type, module);
    }

    void LLVMList::write_item_using_ttype(ASR::ttype_t* el_asr_type, llvm::Value* list, llvm::Value* pos,
                              llvm::Value* item, bool enable_bounds_checking,
                              llvm::Module* module) {
        std::string type_code = ASRUtils::get_type_code(el_asr_type);
        llvm::Type* list_element_type = std::get<2>(typecode2listtype[type_code]);
        llvm::Type* list_type = std::get<0>(typecode2listtype[type_code]);

        if( enable_bounds_checking ) {
            check_index_within_bounds_using_type(list_type, list, pos, module);
        }

        llvm::Value* list_data = llvm_utils->CreateLoad2(list_element_type->getPointerTo(),
                                                         get_pointer_to_list_data_using_type(list_type, list));
        llvm::Value* element_ptr = llvm_utils->create_ptr_gep2(list_element_type, list_data, pos);
        LLVM::CreateStore(*builder, item, element_ptr);
    }

    llvm::Value* LLVMDict::get_pointer_to_keymask(ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type, llvm::Value* dict){
        return llvm_utils->create_gep2(
                get_dict_type(ASRUtils::get_type_code(key_asr_type), ASRUtils::get_type_code(value_asr_type),
                          0, 0, nullptr, nullptr),
                        dict, 3);
    }

    llvm::Value* LLVMDictSeparateChaining::get_pointer_to_keymask(ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type, llvm::Value* dict) {
        return llvm_utils->create_gep2(
                get_dict_type(ASRUtils::get_type_code(key_asr_type), ASRUtils::get_type_code(value_asr_type),
                          0, 0, nullptr, nullptr),
                        dict, 4);
    }

    void LLVMDict::resolve_collision([[maybe_unused]]ASR::expr_t* dict_expr,
        llvm::Value* capacity, llvm::Value* key_hash,
        llvm::Value* key, llvm::Value* key_list,
        llvm::Value* key_mask, llvm::Module* module,
        ASR::ttype_t* key_asr_type, bool for_read) {
        pos_ptr = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        is_key_matching_var = llvm_utils->CreateAlloca(llvm::Type::getInt1Ty(context));
        LLVM::CreateStore(*builder, key_hash, pos_ptr);
        std::string key_type_code = ASRUtils::get_type_code(key_asr_type);


        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");


        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value* pos = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr);
            llvm::Value* key_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context),
                llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context)->getPointerTo(), key_mask, pos));
            llvm::Value* is_key_skip = builder->CreateICmpEQ(key_mask_value,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 3)));
            llvm::Value* is_key_set = builder->CreateICmpNE(key_mask_value,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 0)));
            llvm::Value* is_key_matching = llvm::ConstantInt::get(llvm::Type::getInt1Ty(context),
                                                                  llvm::APInt(1, 0));
            LLVM::CreateStore(*builder, is_key_matching, is_key_matching_var);
            llvm::Value* compare_keys = builder->CreateAnd(is_key_set,
                                            builder->CreateNot(is_key_skip));
            llvm_utils->create_if_else(compare_keys, [&]() {
                llvm::Value* original_key = llvm_utils->list_api->read_item_using_ttype(key_asr_type, key_list, pos,
                                    false, module, LLVM::is_llvm_struct(key_asr_type) || ASRUtils::is_allocatable_descriptor_string(key_asr_type));
                is_key_matching = llvm_utils->is_equal_by_value(key, original_key, module,
                                                                key_asr_type);
                LLVM::CreateStore(*builder, is_key_matching, is_key_matching_var);
            }, [=]() {
            });

            // TODO: Allow safe exit if pos becomes key_hash again.
            // Ideally should not happen as dict will be resized once
            // load factor touches a threshold (which will always be less than 1)
            // so there will be some key which will not be set. However for safety
            // we can add an exit from the loop with a error message.
            llvm::Value *cond = nullptr;
            if( for_read ) {
                cond = builder->CreateAnd(is_key_set, builder->CreateNot(
                            llvm_utils->CreateLoad2(
                                llvm::Type::getInt1Ty(context), is_key_matching_var))
                );
                cond = builder->CreateOr(is_key_skip, cond);
            } else {
                cond = builder->CreateAnd(is_key_set, builder->CreateNot(is_key_skip));
                cond = builder->CreateAnd(cond, builder->CreateNot(
                            llvm_utils->CreateLoad2(
                                llvm::Type::getInt1Ty(context),
                                is_key_matching_var))
                );
            }
            builder->CreateCondBr(cond, loopbody, loopend);
        }


        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* pos = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr);
            pos = builder->CreateAdd(pos, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                                                 llvm::APInt(32, 1)));
            pos = builder->CreateSRem(pos, capacity);
            LLVM::CreateStore(*builder, pos, pos_ptr);
        }


        builder->CreateBr(loophead);


        // end
        llvm_utils->start_new_block(loopend);
    }

    void LLVMDictOptimizedLinearProbing::resolve_collision([[maybe_unused]]ASR::expr_t* dict_expr,
        llvm::Value* capacity, llvm::Value* key_hash,
        llvm::Value* key, llvm::Value* key_list,
        llvm::Value* key_mask, llvm::Module* module,
        ASR::ttype_t* key_asr_type, bool for_read) {

        /**
         * C++ equivalent:
         *
         * pos = key_hash;
         *
         * while( true ) {
         *     is_key_skip = key_mask_value == 3;     // tombstone
         *     is_key_set = key_mask_value != 0;
         *     is_key_matching = 0;
         *
         *     compare_keys = is_key_set && !is_key_skip;
         *     if( compare_keys ) {
         *         original_key = key_list[pos];
         *         is_key_matching = key == original_key;
         *     }
         *
         *     cond;
         *     if( for_read ) {
         *         // for reading, continue to next pos
         *         // even if current pos is tombstone
         *         cond = (is_key_set && !is_key_matching) || is_key_skip;
         *     }
         *     else {
         *         // for writing, do not continue
         *         // if current pos is tombstone
         *         cond = is_key_set && !is_key_matching && !is_key_skip;
         *     }
         *
         *     if( cond ) {
         *         pos += 1;
         *         pos %= capacity;
         *     }
         *     else {
         *         break;
         *     }
         * }
         *
         */
        if( !for_read ) {
            pos_ptr = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        }
        is_key_matching_var = llvm_utils->CreateAlloca(llvm::Type::getInt1Ty(context));

        LLVM::CreateStore(*builder, key_hash, pos_ptr);
        std::string key_type_code = ASRUtils::get_type_code(key_asr_type);

        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value* pos = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr);
            llvm::Value* key_mask_value = llvm_utils->CreateLoad2(
                llvm::Type::getInt8Ty(context),
                llvm_utils->create_ptr_gep2(
                    llvm::Type::getInt8Ty(context), key_mask, pos));
            llvm::Value* is_key_skip = builder->CreateICmpEQ(key_mask_value,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 3)));
            llvm::Value* is_key_set = builder->CreateICmpNE(key_mask_value,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 0)));
            llvm::Value* is_key_matching = llvm::ConstantInt::get(llvm::Type::getInt1Ty(context),
                                                                llvm::APInt(1, 0));
            LLVM::CreateStore(*builder, is_key_matching, is_key_matching_var);
            llvm::Value* compare_keys = builder->CreateAnd(is_key_set,
                                            builder->CreateNot(is_key_skip));
            llvm_utils->create_if_else(compare_keys, [&]() {
                llvm::Value* original_key = llvm_utils->list_api->read_item_using_ttype(key_asr_type, key_list, pos,
                                false, module, LLVM::is_llvm_struct(key_asr_type));
                is_key_matching = llvm_utils->is_equal_by_value(key, original_key, module,
                                                                key_asr_type);
                LLVM::CreateStore(*builder, is_key_matching, is_key_matching_var);
            }, [=]() {
            });
            // TODO: Allow safe exit if pos becomes key_hash again.
            // Ideally should not happen as dict will be resized once
            // load factor touches a threshold (which will always be less than 1)
            // so there will be some key which will not be set. However for safety
            // we can add an exit from the loop with a error message.
            llvm::Value *cond = nullptr;
            if( for_read ) {
                cond = builder->CreateAnd(is_key_set, builder->CreateNot(
                            llvm_utils->CreateLoad2(
                                llvm::Type::getInt1Ty(context),
                                is_key_matching_var))
                        );
                cond = builder->CreateOr(is_key_skip, cond);
            } else {
                cond = builder->CreateAnd(is_key_set, builder->CreateNot(is_key_skip));
                cond = builder->CreateAnd(cond, builder->CreateNot(
                            llvm_utils->CreateLoad2(
                                llvm::Type::getInt1Ty(context),
                                is_key_matching_var))
                        );
            }
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* pos = llvm_utils->CreateLoad2(
                llvm::Type::getInt32Ty(context), pos_ptr);
            pos = builder->CreateAdd(pos, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                                                llvm::APInt(32, 1)));
            pos = builder->CreateSRem(pos, capacity);
            LLVM::CreateStore(*builder, pos, pos_ptr);
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);
    }

    void LLVMDictSeparateChaining::resolve_collision(ASR::expr_t* dict_expr,
        llvm::Value* /*capacity*/, llvm::Value* key_hash,
        llvm::Value* key, llvm::Value* key_value_pair_linked_list,
        llvm::Type* kv_pair_type, llvm::Value* key_mask,
        llvm::Module* module, ASR::ttype_t* key_asr_type) {
        /**
         * C++ equivalent:
         *
         * chain_itr_prev = nullptr;
         *
         * ll_exists = key_mask_value == 1;
         * if( ll_exists ) {
         *     chain_itr = ll_head;
         * }
         * else {
         *     chain_itr = nullptr;
         * }
         * is_key_matching = 0;
         *
         * while( chain_itr != nullptr && !is_key_matching ) {
         *     is_key_matching = (key == kv_struct_key);
         *     if( !is_key_matching ) {
         *         // update for next iteration
         *         chain_itr_prev = chain_itr;
         *         chain_itr = next_kv_struct;  // (*chain_itr)[2]
         *     }
         * }
         *
         * // now, chain_itr either points to kv or is nullptr
         *
         */
        chain_itr = llvm_utils->CreateAlloca(llvm::Type::getInt8Ty(context)->getPointerTo());
        chain_itr_prev = llvm_utils->CreateAlloca(llvm::Type::getInt8Ty(context)->getPointerTo());
        is_key_matching_var = llvm_utils->CreateAlloca(llvm::Type::getInt1Ty(context));

        LLVM::CreateStore(*builder,
                llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()), chain_itr_prev);
        llvm::Value* key_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context),
            llvm_utils->create_ptr_gep2(
                llvm::Type::getInt8Ty(context),
                key_mask, key_hash));
        llvm_utils->create_if_else(builder->CreateICmpEQ(key_mask_value,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1))), [&]() {
            llvm::Value* kv_ll_i8 = builder->CreateBitCast(key_value_pair_linked_list,
                                                            llvm::Type::getInt8Ty(context)->getPointerTo());
            LLVM::CreateStore(*builder, kv_ll_i8, chain_itr);
        }, [&]() {
            LLVM::CreateStore(*builder,
                    llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()), chain_itr);
        });
        LLVM::CreateStore(*builder,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(1, 0)),
            is_key_matching_var
        );
        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value *cond = builder->CreateICmpNE(
                llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), chain_itr),
                llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo())
            );
            cond = builder->CreateAnd(cond, builder->CreateNot(
                    llvm_utils->CreateLoad2(llvm::Type::getInt1Ty(context), is_key_matching_var)));
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* kv_struct_i8 = llvm_utils->CreateLoad2(
                llvm::Type::getInt8Ty(context)->getPointerTo(), chain_itr);
            llvm::Value* kv_struct = builder->CreateBitCast(kv_struct_i8, kv_pair_type->getPointerTo());
            llvm::Type* llvm_key_type = llvm_utils->get_type_from_ttype_t_util(dict_expr, key_asr_type, module);
            llvm::Value* kv_struct_key = llvm_utils->create_gep2(kv_pair_type, kv_struct, 0);
            if( !(LLVM::is_llvm_struct(key_asr_type) || ASRUtils::is_allocatable_descriptor_string(key_asr_type)) ) {
                kv_struct_key = llvm_utils->CreateLoad2(llvm_key_type, kv_struct_key);
            }
            LLVM::CreateStore(*builder, llvm_utils->is_equal_by_value(key, kv_struct_key,
                                module, key_asr_type), is_key_matching_var);
            llvm_utils->create_if_else(builder->CreateNot(llvm_utils->CreateLoad2(
                llvm::Type::getInt1Ty(context), is_key_matching_var)), [&]() {
                LLVM::CreateStore(*builder, kv_struct_i8, chain_itr_prev);
                llvm::Value* next_kv_struct = llvm_utils->CreateLoad2(
                    llvm::Type::getInt8Ty(context)->getPointerTo(),
                    llvm_utils->create_gep2(
                        kv_pair_type, kv_struct, 2));
                LLVM::CreateStore(*builder, next_kv_struct, chain_itr);
            }, []() {});
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);
    }

    void LLVMDict::resolve_collision_for_write(
        ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key_hash,
        llvm::Value* key, llvm::Value* value,
        llvm::Module* module, ASR::ttype_t* key_asr_type,
        ASR::ttype_t* value_asr_type) {
        ASR::Dict_t* dict_type = ASR::down_cast<ASR::Dict_t>(ASRUtils::expr_type(dict_expr));
        llvm::Type* dict_type_ = get_dict_type(ASRUtils::get_type_code(dict_type->m_key_type), ASRUtils::get_type_code(dict_type->m_value_type), 0, 0, nullptr, nullptr);
        llvm::Value* key_list = get_key_list(dict_type_, dict);
        llvm::Value* value_list = get_value_list(dict_type_, dict);

        llvm::Value* key_mask = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_keymask(key_asr_type, value_asr_type, dict));
        llvm::Value* capacity = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_capacity_using_type(key_asr_type, value_asr_type, dict));
        this->resolve_collision(nullptr, capacity, key_hash, key, key_list, key_mask, module, key_asr_type);
        llvm::Value* pos = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr);
        llvm_utils->list_api->write_item(dict_expr, key_list, pos, key,
                                         key_asr_type, false, module);
        llvm_utils->list_api->write_item(dict_expr, value_list, pos, value,
                                         value_asr_type, false, module);
        llvm::Value* key_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context),
            llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context)->getPointerTo(), key_mask, pos));
        llvm::Value* is_slot_empty = builder->CreateICmpEQ(key_mask_value,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 0)));
        is_slot_empty = builder->CreateOr(is_slot_empty, builder->CreateICmpEQ(key_mask_value,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 3))));
        llvm::Value* occupancy_ptr = get_pointer_to_occupancy(dict_type_, dict);
        is_slot_empty = builder->CreateZExt(is_slot_empty, llvm::Type::getInt32Ty(context));
        llvm::Value* occupancy = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), occupancy_ptr);
        LLVM::CreateStore(*builder, builder->CreateAdd(occupancy, is_slot_empty),
                          occupancy_ptr);
        LLVM::CreateStore(*builder,
                          llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)),
                          llvm_utils->create_ptr_gep2(
                            llvm::Type::getInt8Ty(context)->getPointerTo(), key_mask, pos));
    }

    void LLVMDictOptimizedLinearProbing::resolve_collision_for_write(
        ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key_hash,
        llvm::Value* key, llvm::Value* value,
        llvm::Module* module, ASR::ttype_t* key_asr_type,
        ASR::ttype_t* value_asr_type) {

        /**
         * C++ equivalent:
         *
         * resolve_collision();     // modifies pos

         * key_list[pos] = key;
         * value_list[pos] = value;

         * key_mask_value = key_mask[pos];
         * is_slot_empty = key_mask_value == 0 || key_mask_value == 3;
         * occupancy += is_slot_empty;

         * linear_prob_happened = (key_hash != pos) || (key_mask[key_hash] == 2);
         * set_max_2 = linear_prob_happened ? 2 : 1;
         * key_mask[key_hash] = set_max_2;
         * key_mask[pos] = set_max_2;
         *
         */
        llvm::Type* dict_Type = get_dict_type(ASRUtils::get_type_code(key_asr_type), ASRUtils::get_type_code(value_asr_type), 0, 0, nullptr, nullptr);
        llvm::Value* key_list = get_key_list(dict_Type, dict);
        llvm::Value* value_list = get_value_list(dict_Type, dict);
        llvm::Value* key_mask = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_keymask(key_asr_type, value_asr_type, dict));
        llvm::Value* capacity = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_capacity_using_type(key_asr_type, value_asr_type, dict));
        this->resolve_collision(dict_expr, capacity, key_hash, key, key_list, key_mask, module, key_asr_type);
        llvm::Value* pos = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), pos_ptr);
        llvm_utils->list_api->write_item(dict_expr, key_list, pos, key,
                                         key_asr_type, false, module);
        llvm_utils->list_api->write_item(dict_expr, value_list, pos, value,
                                         value_asr_type, false, module);

        llvm::Value* key_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context),
            llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), key_mask, pos));
        llvm::Value* is_slot_empty = builder->CreateICmpEQ(key_mask_value,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 0)));
        is_slot_empty = builder->CreateOr(is_slot_empty, builder->CreateICmpEQ(key_mask_value,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 3))));
        llvm::Value* occupancy_ptr = get_pointer_to_occupancy(dict_Type, dict);
        is_slot_empty = builder->CreateZExt(is_slot_empty, llvm::Type::getInt32Ty(context));
        llvm::Value* occupancy = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), occupancy_ptr);
        LLVM::CreateStore(*builder, builder->CreateAdd(occupancy, is_slot_empty),
                          occupancy_ptr);

        llvm::Value* linear_prob_happened = builder->CreateICmpNE(key_hash, pos);
        linear_prob_happened = builder->CreateOr(linear_prob_happened,
            builder->CreateICmpEQ(
                llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context),
                    llvm_utils->create_ptr_gep2(
                        llvm::Type::getInt8Ty(context), key_mask, key_hash)),
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 2)
            ))
        );
        llvm::Value* set_max_2 = builder->CreateSelect(linear_prob_happened,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 2)),
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)));
        LLVM::CreateStore(*builder, set_max_2, llvm_utils->create_ptr_gep2(
            llvm::Type::getInt8Ty(context), key_mask, key_hash));
        LLVM::CreateStore(*builder, set_max_2, llvm_utils->create_ptr_gep2(
            llvm::Type::getInt8Ty(context), key_mask, pos));
    }

    void LLVMDictSeparateChaining::resolve_collision_for_write(
        ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key_hash,
        llvm::Value* key, llvm::Value* value,
        llvm::Module* module, ASR::ttype_t* key_asr_type,
        ASR::ttype_t* value_asr_type) {

        /**
         * C++ equivalent:
         *
         * kv_linked_list = key_value_pairs[key_hash];
         * resolve_collision(key);   // modifies chain_itr
         * do_insert = chain_itr == nullptr;
         *
         * if( do_insert ) {
         *     if( chain_itr_prev != nullptr ) {
         *         new_kv_struct = malloc(kv_struct_size);
         *         new_kv_struct[0] = key;
         *         new_kv_struct[1] = value;
         *         new_kv_struct[2] = nullptr;
         *         chain_itr_prev[2] = new_kv_struct;
         *     }
         *     else {
         *         kv_linked_list[0] = key;
         *         kv_linked_list[1] = value;
         *         kv_linked_list[2] = nullptr;
         *     }
         *     occupancy += 1;
         * }
         * else {
         *     kv_struct[0] = key;
         *     kv_struct[1] = value;
         * }
         *
         * buckets_filled_delta = key_mask[key_hash] == 0;
         * buckets_filled += buckets_filled_delta;
         * key_mask[key_hash] = 1;
         *
         */
        llvm::Type* dict_typ = get_dict_type(ASRUtils::get_type_code(key_asr_type), ASRUtils::get_type_code(value_asr_type), 0, 0, nullptr, nullptr);
        llvm::Value* capacity = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_capacity(dict_typ, dict));
        llvm::Type* kv_pair_type = get_key_value_pair_type(key_asr_type, value_asr_type);
        llvm::Value* key_value_pairs = llvm_utils->CreateLoad2(kv_pair_type->getPointerTo(),
                                                               get_pointer_to_key_value_pairs_using_type(key_asr_type, value_asr_type, dict));
        llvm::Value* key_value_pair_linked_list = llvm_utils->create_ptr_gep2(
            kv_pair_type, key_value_pairs, key_hash);
        llvm::Value* key_mask = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_keymask(key_asr_type, value_asr_type, dict));
        llvm::Type* kv_struct_type = get_key_value_pair_type(key_asr_type, value_asr_type);
        this->resolve_collision(dict_expr, capacity, key_hash, key, key_value_pair_linked_list,
                                kv_struct_type, key_mask, module, key_asr_type);
        llvm::Value* kv_struct_i8 = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context)->getPointerTo(), chain_itr);

        llvm::Function *fn = builder->GetInsertBlock()->getParent();
        llvm::BasicBlock *thenBB = llvm::BasicBlock::Create(context, "then", fn);
        llvm::BasicBlock *elseBB = llvm::BasicBlock::Create(context, "else");
        llvm::BasicBlock *mergeBB = llvm::BasicBlock::Create(context, "ifcont");
        llvm::Value* do_insert = builder->CreateICmpEQ(kv_struct_i8,
            llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()));
        builder->CreateCondBr(do_insert, thenBB, elseBB);

        builder->SetInsertPoint(thenBB);
        {
            llvm_utils->create_if_else(builder->CreateICmpNE(
                    llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), chain_itr_prev),
                    llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo())), [&]() {
                llvm::DataLayout data_layout(module->getDataLayout());
                size_t kv_struct_size = data_layout.getTypeAllocSize(kv_struct_type);
                llvm::Value* malloc_size = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), kv_struct_size);
                llvm::Value* one = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 1);
                llvm::Value* new_kv_struct_i8 = LLVM::lfortran_calloc(context, *module, *builder, one, malloc_size);
                llvm::Value* new_kv_struct = builder->CreateBitCast(new_kv_struct_i8, kv_struct_type->getPointerTo());
                llvm_utils->deepcopy(dict_expr, key, llvm_utils->create_gep2(kv_pair_type, new_kv_struct, 0), key_asr_type, key_asr_type, module);
                llvm_utils->deepcopy(dict_expr, value, llvm_utils->create_gep2(kv_pair_type, new_kv_struct, 1), value_asr_type, value_asr_type, module);
                LLVM::CreateStore(*builder,
                    llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()),
                    llvm_utils->create_gep2(kv_pair_type, new_kv_struct, 2));
                llvm::Value* kv_struct_prev_i8 = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), chain_itr_prev);
                llvm::Value* kv_struct_prev = builder->CreateBitCast(kv_struct_prev_i8, kv_struct_type->getPointerTo());
                LLVM::CreateStore(*builder, new_kv_struct_i8, llvm_utils->create_gep2(
                    kv_pair_type, kv_struct_prev, 2));
            }, [&]() {
                llvm_utils->deepcopy(dict_expr, key, llvm_utils->create_gep2(kv_pair_type, key_value_pair_linked_list, 0), key_asr_type, key_asr_type,module);
                llvm_utils->deepcopy(dict_expr, value, llvm_utils->create_gep2(kv_pair_type, key_value_pair_linked_list, 1), value_asr_type, value_asr_type, module);
                LLVM::CreateStore(*builder,
                    llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()),
                    llvm_utils->create_gep2(
                        kv_pair_type, key_value_pair_linked_list, 2));
            });
            llvm::Type* dict_typ = get_dict_type(ASRUtils::get_type_code(key_asr_type), ASRUtils::get_type_code(value_asr_type), 0, 0, nullptr, nullptr);
            llvm::Value* occupancy_ptr = get_pointer_to_occupancy(dict_typ, dict);
            llvm::Value* occupancy = llvm_utils->CreateLoad2(
                llvm::Type::getInt32Ty(context), occupancy_ptr);
            occupancy = builder->CreateAdd(occupancy,
                llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 1));
            LLVM::CreateStore(*builder, occupancy, occupancy_ptr);
        }
        builder->CreateBr(mergeBB);
        llvm_utils->start_new_block(elseBB);
        {
            llvm::Value* kv_struct = builder->CreateBitCast(kv_struct_i8, kv_struct_type->getPointerTo());
            llvm_utils->deepcopy(dict_expr, key, llvm_utils->create_gep2(kv_pair_type, kv_struct, 0), key_asr_type, key_asr_type, module);
            llvm_utils->deepcopy(dict_expr, value, llvm_utils->create_gep2(kv_pair_type, kv_struct, 1), value_asr_type, value_asr_type, module);
        }
        llvm_utils->start_new_block(mergeBB);
        llvm::Value* buckets_filled_ptr = get_pointer_to_number_of_filled_buckets_using_type(key_asr_type, value_asr_type, dict);
        llvm::Value* key_mask_value_ptr = llvm_utils->create_ptr_gep2(
            llvm::Type::getInt8Ty(context), key_mask, key_hash);
        llvm::Value* key_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context), key_mask_value_ptr);
        llvm::Value* buckets_filled_delta = builder->CreateICmpEQ(key_mask_value,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 0)));
        llvm::Value* buckets_filled = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), buckets_filled_ptr);
        buckets_filled = builder->CreateAdd(
            buckets_filled,
            builder->CreateZExt(buckets_filled_delta, llvm::Type::getInt32Ty(context))
        );
        LLVM::CreateStore(*builder, buckets_filled, buckets_filled_ptr);
        LLVM::CreateStore(*builder,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)),
            key_mask_value_ptr);
    }

    llvm::Value* LLVMDict::resolve_collision_for_read([[maybe_unused]] ASR::expr_t* dict_expr,
        llvm::Value* dict, llvm::Value* key_hash,
        llvm::Value* key, llvm::Module* module,
        ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type) {
        llvm::Type* dict_Type = get_dict_type(ASRUtils::get_type_code(key_asr_type), ASRUtils::get_type_code(value_asr_type), 0, 0, nullptr, nullptr);
        llvm::Value* key_list = get_key_list(dict_Type, dict);
        llvm::Value* value_list = get_value_list(dict_Type, dict);
        llvm::Value* key_mask = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_keymask(key_asr_type, value_asr_type, dict));
        llvm::Value* capacity = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_capacity_using_type(key_asr_type, value_asr_type, dict));
        this->resolve_collision(nullptr, capacity, key_hash, key, key_list, key_mask, module, key_asr_type, true);
        llvm::Value* pos = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), pos_ptr);
        llvm::Value* item = llvm_utils->list_api->read_item_using_ttype(value_asr_type, value_list, pos, false, module, true);
        return item;
    }

    llvm::Value* LLVMDict::resolve_collision_for_read_with_bound_check([[maybe_unused]] ASR::expr_t* dict_expr,
        llvm::Value* dict, llvm::Value* key_hash,
        llvm::Value* key, llvm::Module* module,
        ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type) {
        llvm::Type* dict_Type = get_dict_type(ASRUtils::get_type_code(key_asr_type), ASRUtils::get_type_code(value_asr_type), 0, 0, nullptr, nullptr);
        llvm::Value* key_list = get_key_list(dict_Type, dict);
        llvm::Value* value_list = get_value_list(dict_Type, dict);
        llvm::Value* key_mask = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_keymask(key_asr_type, value_asr_type, dict));
        llvm::Value* capacity = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_capacity_using_type(key_asr_type, value_asr_type, dict));
        this->resolve_collision(nullptr, capacity, key_hash, key, key_list, key_mask, module, key_asr_type, true);
        llvm::Value* pos = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), pos_ptr);
        llvm::Value* is_key_matching = llvm_utils->is_equal_by_value(key,
            llvm_utils->list_api->read_item_using_ttype(key_asr_type, key_list, pos, false, module,
                LLVM::is_llvm_struct(key_asr_type) || ASRUtils::is_allocatable_descriptor_string(key_asr_type)), module, key_asr_type);

        llvm_utils->create_if_else(is_key_matching, [&]() {
        }, [&]() {
            std::string message = "The dict does not contain the specified key";
            llvm::Value *fmt_ptr = LCompilers::create_global_string_ptr(context, *module, *builder, "KeyError: %s\n");
            llvm::Value *fmt_ptr2 = LCompilers::create_global_string_ptr(context, *module, *builder, message);
            print_error(context, *module, *builder, {fmt_ptr, fmt_ptr2});
            int exit_code_int = 1;
            llvm::Value *exit_code = llvm::ConstantInt::get(context,
                    llvm::APInt(32, exit_code_int));
            exit(context, *module, *builder, exit_code);
        });
        llvm::Value* item = llvm_utils->list_api->read_item_using_ttype(value_asr_type, value_list, pos,
                                                false, module, false);
        return item;
    }

    void LLVMDict::_check_key_present_or_default(ASR::expr_t* dict_expr, llvm::Module* module, llvm::Value *key, llvm::Value *key_list,
        ASR::ttype_t* key_asr_type, llvm::Value *value_list, ASR::ttype_t* value_asr_type, llvm::Value *pos,
        llvm::Value *def_value, llvm::Value* &result) {
        std::string key_type_code = ASRUtils::get_type_code(key_asr_type);
        std::string value_type_code = ASRUtils::get_type_code(value_asr_type);
        llvm::Value* is_key_matching = llvm_utils->is_equal_by_value(key,
            llvm_utils->list_api->read_item_using_ttype(key_asr_type, key_list, pos, false, module,
                LLVM::is_llvm_struct(key_asr_type) || ASRUtils::is_allocatable_descriptor_string(key_asr_type)), module, key_asr_type);
        llvm_utils->create_if_else(is_key_matching, [&]() {
            llvm::Value* item = llvm_utils->list_api->read_item_using_ttype(value_asr_type, value_list, pos,
                                                false, module, false);
            LLVM::CreateStore(*builder, item, result);
        }, [=]() {
            llvm::Type* llvm_value_type = llvm_utils->get_type_from_ttype_t_util(dict_expr,
                value_asr_type, module);
            LLVM::CreateStore(*builder, llvm_utils->CreateLoad2(llvm_value_type, def_value), result);
        });
    }

    llvm::Value* LLVMDict::resolve_collision_for_read_with_default(ASR::expr_t* dict_expr,
        llvm::Value* dict, llvm::Value* key_hash,
        llvm::Value* key, llvm::Module* module,
        ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type,
        llvm::Value* def_value) {
        llvm::Type* dict_Type = get_dict_type(ASRUtils::get_type_code(key_asr_type), ASRUtils::get_type_code(value_asr_type), 0, 0, nullptr, nullptr);
        llvm::Value* key_list = get_key_list(dict_Type, dict);
        llvm::Value* value_list = get_value_list(dict_Type, dict);
        llvm::Value* key_mask = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_keymask(key_asr_type, value_asr_type, dict));
        llvm::Value* capacity = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_capacity_using_type(key_asr_type, value_asr_type, dict));
        this->resolve_collision(nullptr, capacity, key_hash, key, key_list, key_mask, module, key_asr_type, true);
        llvm::Value* pos = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), pos_ptr);
        std::pair<std::string, std::string> llvm_key = std::make_pair(
            ASRUtils::get_type_code(key_asr_type),
            ASRUtils::get_type_code(value_asr_type)
        );
        llvm::Type* value_type = std::get<2>(typecode2dicttype[llvm_key]).second;
        llvm::Value* result = llvm_utils->CreateAlloca(value_type);
        _check_key_present_or_default(dict_expr, module, key, key_list, key_asr_type, value_list,
                                        value_asr_type, pos, def_value, result);
        return result;
    }

    llvm::Value* LLVMDictOptimizedLinearProbing::resolve_collision_for_read_with_bound_check(ASR::expr_t* dict_expr,
        llvm::Value* dict, llvm::Value* key_hash,
        llvm::Value* key, llvm::Module* module,
        ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type) {

        /**
         * C++ equivalent:
         *
         * key_mask_value = key_mask[key_hash];
         * is_prob_not_needed = key_mask_value == 1;
         * if( is_prob_not_needed ) {
         *     is_key_matching = key == key_list[key_hash];
         *     if( is_key_matching ) {
         *         pos = key_hash;
         *     }
         *     else {
         *         exit(1); // key not present
         *     }
         * }
         * else {
         *     resolve_collision(key, for_read=true);  // modifies pos
         * }
         *
         * is_key_matching = key == key_list[pos];
         * if( !is_key_matching ) {
         *     exit(1); // key not present
         * }
         *
         * return value_list[pos];
         */

        llvm::Type* dict_Type = get_dict_type(ASRUtils::get_type_code(key_asr_type), ASRUtils::get_type_code(value_asr_type), 0, 0, nullptr, nullptr);
        llvm::Value* key_list = get_key_list(dict_Type, dict);
        llvm::Value* value_list = get_value_list(dict_Type, dict);
        llvm::Value* key_mask = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_keymask(key_asr_type, value_asr_type, dict));
        llvm::Value* capacity = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_capacity_using_type(key_asr_type, value_asr_type, dict));
        pos_ptr = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        llvm::Function *fn = builder->GetInsertBlock()->getParent();
        llvm::BasicBlock *thenBB = llvm::BasicBlock::Create(context, "then", fn);
        llvm::BasicBlock *elseBB = llvm::BasicBlock::Create(context, "else");
        llvm::BasicBlock *mergeBB = llvm::BasicBlock::Create(context, "ifcont");
        llvm::Value* key_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context),
            llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), key_mask, key_hash));
        llvm::Value* is_prob_not_neeeded = builder->CreateICmpEQ(key_mask_value,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)));
        builder->CreateCondBr(is_prob_not_neeeded, thenBB, elseBB);
        builder->SetInsertPoint(thenBB);
        {
            // A single by value comparison is needed even though
            // we don't need to do linear probing. This is because
            // the user can provide a key which is absent in the dict
            // but is giving the same hash value as one of the keys present in the dict.
            // In the above case we will end up returning value for a key
            // which is not present in the dict. Instead we should return an error
            // which is done in the below code.
            llvm::Value* is_key_matching = llvm_utils->is_equal_by_value(key,
                llvm_utils->list_api->read_item_using_ttype(key_asr_type, key_list, key_hash, false, module,
                    LLVM::is_llvm_struct(key_asr_type)), module, key_asr_type);

            llvm_utils->create_if_else(is_key_matching, [=]() {
                LLVM::CreateStore(*builder, key_hash, pos_ptr);
            }, [&]() {
                std::string message = "The dict does not contain the specified key";
                llvm::Value *fmt_ptr = LCompilers::create_global_string_ptr(context, *module, *builder, "KeyError: %s\n");
                llvm::Value *fmt_ptr2 = LCompilers::create_global_string_ptr(context, *module, *builder, message);
                print_error(context, *module, *builder, {fmt_ptr, fmt_ptr2});
                int exit_code_int = 1;
                llvm::Value *exit_code = llvm::ConstantInt::get(context,
                        llvm::APInt(32, exit_code_int));
                exit(context, *module, *builder, exit_code);
            });
        }
        builder->CreateBr(mergeBB);
        llvm_utils->start_new_block(elseBB);
        {
            this->resolve_collision(dict_expr, capacity, key_hash, key, key_list, key_mask,
                           module, key_asr_type, true);
        }
        llvm_utils->start_new_block(mergeBB);
        llvm::Value* pos = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr);
        // Check if the actual key is present or not
        llvm::Value* is_key_matching = llvm_utils->is_equal_by_value(key,
                llvm_utils->list_api->read_item_using_ttype(key_asr_type, key_list, pos, false, module,
                    LLVM::is_llvm_struct(key_asr_type)), module, key_asr_type);

        llvm_utils->create_if_else(is_key_matching, [&]() {
        }, [&]() {
            std::string message = "The dict does not contain the specified key";
            llvm::Value *fmt_ptr = LCompilers::create_global_string_ptr(context, *module, *builder, "KeyError: %s\n");
            llvm::Value *fmt_ptr2 = LCompilers::create_global_string_ptr(context, *module, *builder, message);
            print_error(context, *module, *builder, {fmt_ptr, fmt_ptr2});
            int exit_code_int = 1;
            llvm::Value *exit_code = llvm::ConstantInt::get(context,
                    llvm::APInt(32, exit_code_int));
            exit(context, *module, *builder, exit_code);
        });
        llvm::Value* item = llvm_utils->list_api->read_item_using_ttype(value_asr_type, value_list, pos,
                                                        false, module, true);
        return item;
    }

    llvm::Value* LLVMDictOptimizedLinearProbing::resolve_collision_for_read(ASR::expr_t* dict_expr,
        llvm::Value* dict, llvm::Value* key_hash,
        llvm::Value* key, llvm::Module* module,
        ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type) {
        llvm::Type* dict_Type = get_dict_type(ASRUtils::get_type_code(key_asr_type), ASRUtils::get_type_code(value_asr_type), 0, 0, nullptr, nullptr);
        llvm::Value* key_list = get_key_list(dict_Type, dict);
        llvm::Value* value_list = get_value_list(dict_Type, dict);
        llvm::Value* key_mask = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_keymask(key_asr_type, value_asr_type, dict));
        llvm::Value* capacity = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_capacity_using_type(key_asr_type, value_asr_type, dict));
        pos_ptr = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        llvm::Function *fn = builder->GetInsertBlock()->getParent();
        llvm::BasicBlock *thenBB = llvm::BasicBlock::Create(context, "then", fn);
        llvm::BasicBlock *elseBB = llvm::BasicBlock::Create(context, "else");
        llvm::BasicBlock *mergeBB = llvm::BasicBlock::Create(context, "ifcont");
        llvm::Value* key_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context),
            llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), key_mask, key_hash));
        llvm::Value* is_prob_not_neeeded = builder->CreateICmpEQ(key_mask_value,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)));
        builder->CreateCondBr(is_prob_not_neeeded, thenBB, elseBB);
        builder->SetInsertPoint(thenBB);
        {
            // A single by value comparison is needed even though
            // we don't need to do linear probing. This is because
            // the user can provide a key which is absent in the dict
            // but is giving the same hash value as one of the keys present in the dict.
            // In the above case we will end up returning value for a key
            // which is not present in the dict. Instead we should return an error
            // which is done in the below code.
            llvm::Value* is_key_matching = llvm_utils->is_equal_by_value(key,
                llvm_utils->list_api->read_item_using_ttype(key_asr_type, key_list, key_hash, false, module,
                    LLVM::is_llvm_struct(key_asr_type)), module, key_asr_type);

            llvm_utils->create_if_else(is_key_matching, [=]() {
                LLVM::CreateStore(*builder, key_hash, pos_ptr);
            }, [=]() {
            });
        }
        builder->CreateBr(mergeBB);
        llvm_utils->start_new_block(elseBB);
        {
            this->resolve_collision(dict_expr, capacity, key_hash, key, key_list, key_mask,
                           module, key_asr_type, true);
        }
        llvm_utils->start_new_block(mergeBB);
        llvm::Value* pos = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr);
        llvm::Value* item = llvm_utils->list_api->read_item_using_ttype(value_asr_type, value_list, pos,
                                                        false, module, true);
        return item;
    }

    llvm::Value* LLVMDictOptimizedLinearProbing::resolve_collision_for_read_with_default(ASR::expr_t* dict_expr,
        llvm::Value* dict, llvm::Value* key_hash,
        llvm::Value* key, llvm::Module* module,
        ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type,
        llvm::Value *def_value) {
        llvm::Type* dict_Type = get_dict_type(ASRUtils::get_type_code(key_asr_type), ASRUtils::get_type_code(value_asr_type), 0, 0, nullptr, nullptr);
        llvm::Value* key_list = get_key_list(dict_Type, dict);
        llvm::Value* value_list = get_value_list(dict_Type, dict);
        llvm::Value* key_mask
            = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_keymask(key_asr_type, value_asr_type, dict));
        llvm::Value* capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_capacity_using_type(key_asr_type, value_asr_type, dict));
        pos_ptr = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        std::pair<std::string, std::string> llvm_key = std::make_pair(
            ASRUtils::get_type_code(key_asr_type),
            ASRUtils::get_type_code(value_asr_type)
        );
        llvm::Type* value_type = std::get<2>(typecode2dicttype[llvm_key]).second;
        llvm::Value* result = llvm_utils->CreateAlloca(value_type);
        llvm::Function *fn = builder->GetInsertBlock()->getParent();
        llvm::BasicBlock *thenBB = llvm::BasicBlock::Create(context, "then", fn);
        llvm::BasicBlock *elseBB = llvm::BasicBlock::Create(context, "else");
        llvm::BasicBlock *mergeBB = llvm::BasicBlock::Create(context, "ifcont");
        llvm::Value* key_mask_value = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context), llvm_utils->create_ptr_gep2(dict_Type, key_mask, key_hash));
        llvm::Value* is_prob_not_neeeded = builder->CreateICmpEQ(key_mask_value,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)));
        builder->CreateCondBr(is_prob_not_neeeded, thenBB, elseBB);
        builder->SetInsertPoint(thenBB);
        {
            llvm::Value* is_key_matching = llvm_utils->is_equal_by_value(key,
                llvm_utils->list_api->read_item_using_ttype(key_asr_type, key_list, key_hash, false, module,
                    LLVM::is_llvm_struct(key_asr_type)), module, key_asr_type);
            llvm_utils->create_if_else(is_key_matching, [=]() {
                LLVM::CreateStore(*builder, key_hash, pos_ptr);
            }, [=]() {
                LLVM::CreateStore(*builder, llvm_utils->CreateLoad2(value_type, def_value), result);
            });
        }
        builder->CreateBr(mergeBB);
        llvm_utils->start_new_block(elseBB);
        {
            this->resolve_collision(dict_expr, capacity, key_hash, key, key_list, key_mask,
                           module, key_asr_type, true);
        }
        llvm_utils->start_new_block(mergeBB);
        llvm::Value* pos = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr);
        _check_key_present_or_default(dict_expr, module, key, key_list, key_asr_type, value_list,
                                      value_asr_type, pos, def_value, result);
        return result;
    }

    llvm::Value* LLVMDictSeparateChaining::resolve_collision_for_read([[maybe_unused]] ASR::expr_t* dict_expr,
        llvm::Value* dict, llvm::Value* key_hash,
        llvm::Value* key, llvm::Module* module,
        ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type) {
        llvm::Type* kv_struct_type = get_key_value_pair_type(key_asr_type, value_asr_type);
        llvm::Value* capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                        get_pointer_to_capacity_using_type(key_asr_type, value_asr_type, dict));
        llvm::Value* key_value_pairs = llvm_utils->CreateLoad2(kv_struct_type->getPointerTo(),
                                    get_pointer_to_key_value_pairs_using_type(key_asr_type, value_asr_type, dict));
        llvm::Value* key_value_pair_linked_list = llvm_utils->create_ptr_gep2(
            kv_struct_type, key_value_pairs, key_hash);
        llvm::Value* key_mask = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_keymask(key_asr_type, value_asr_type, dict));

        this->resolve_collision(nullptr, capacity, key_hash, key, key_value_pair_linked_list,
                                kv_struct_type, key_mask, module, key_asr_type);
        std::pair<std::string, std::string> llvm_key = std::make_pair(
            ASRUtils::get_type_code(key_asr_type),
            ASRUtils::get_type_code(value_asr_type)
        );
        llvm::Type* value_type = std::get<2>(typecode2dicttype[llvm_key]).second;
        tmp_value_ptr = llvm_utils->CreateAlloca(value_type);
        llvm::Value* kv_struct_i8 = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), chain_itr);
        llvm::Value* kv_struct = builder->CreateBitCast(kv_struct_i8, kv_struct_type->getPointerTo());
        llvm::Value* value = llvm_utils->CreateLoad2(value_type, llvm_utils->create_gep2(kv_struct_type, kv_struct, 1));
        LLVM::CreateStore(*builder, value, tmp_value_ptr);
        return tmp_value_ptr;
    }

    llvm::Value* LLVMDictSeparateChaining::resolve_collision_for_read_with_bound_check([[maybe_unused]] ASR::expr_t* dict_expr,
        llvm::Value* dict, llvm::Value* key_hash,
        llvm::Value* key, llvm::Module* module,
        ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type) {
        /**
         * C++ equivalent:
         *
         * resolve_collision(key);   // modified chain_itr
         * does_kv_exist = key_mask[key_hash] == 1 && chain_itr != nullptr;
         * if( !does_key_exist ) {
         *     exit(1); // KeyError
         * }
         *
         */

        llvm::Type* kv_struct_type = get_key_value_pair_type(key_asr_type, value_asr_type);
        llvm::Value* capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                            get_pointer_to_capacity_using_type(key_asr_type, value_asr_type, dict));
        llvm::Value* key_value_pairs = llvm_utils->CreateLoad2(kv_struct_type->getPointerTo(),
                                            get_pointer_to_key_value_pairs_using_type(key_asr_type, value_asr_type, dict));

        llvm::Value* key_value_pair_linked_list = llvm_utils->create_ptr_gep2(kv_struct_type, key_value_pairs, key_hash);
        llvm::Value* key_mask = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_keymask(key_asr_type, value_asr_type, dict));
        this->resolve_collision(nullptr, capacity, key_hash, key, key_value_pair_linked_list,
                                kv_struct_type, key_mask, module, key_asr_type);

        std::pair<std::string, std::string> llvm_key = std::make_pair(
            ASRUtils::get_type_code(key_asr_type),
            ASRUtils::get_type_code(value_asr_type)
        );

        llvm::Type* value_type = std::get<2>(typecode2dicttype[llvm_key]).second;
        tmp_value_ptr = llvm_utils->CreateAlloca(value_type);
        llvm::Value* key_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context),
            llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), key_mask, key_hash));
        llvm::Value* does_kv_exists = builder->CreateICmpEQ(key_mask_value,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)));
        does_kv_exists = builder->CreateAnd(does_kv_exists,
            builder->CreateICmpNE(llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), chain_itr),
            llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()))
        );

        llvm_utils->create_if_else(does_kv_exists, [&]() {
            llvm::Value* kv_struct_i8 = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(),chain_itr);
            llvm::Value* kv_struct = builder->CreateBitCast(kv_struct_i8, kv_struct_type->getPointerTo());
            llvm::Value* value = llvm_utils->CreateLoad2(value_type, llvm_utils->create_gep2(kv_struct_type, kv_struct, 1));
            LLVM::CreateStore(*builder, value, tmp_value_ptr);
        }, [&]() {
            std::string message = "The dict does not contain the specified key";
            llvm::Value *fmt_ptr = LCompilers::create_global_string_ptr(context, *module, *builder, "KeyError: %s\n");
            llvm::Value *fmt_ptr2 = LCompilers::create_global_string_ptr(context, *module, *builder, message);
            print_error(context, *module, *builder, {fmt_ptr, fmt_ptr2});
            int exit_code_int = 1;
            llvm::Value *exit_code = llvm::ConstantInt::get(context,
                    llvm::APInt(32, exit_code_int));
            exit(context, *module, *builder, exit_code);
        });
        return tmp_value_ptr;
    }

    llvm::Value* LLVMDictSeparateChaining::resolve_collision_for_read_with_default(ASR::expr_t* dict_expr,
        llvm::Value* dict, llvm::Value* key_hash,
        llvm::Value* key, llvm::Module* module,
        ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type, llvm::Value *def_value) {
        llvm::Type* dict_Type = get_dict_type(ASRUtils::get_type_code(key_asr_type), ASRUtils::get_type_code(value_asr_type), 0, 0, nullptr, nullptr);
        llvm::Value* capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_capacity(dict_Type, dict));
        llvm::Type* kv_struct_type = get_key_value_pair_type(key_asr_type, value_asr_type);
        llvm::Value* key_value_pairs = llvm_utils->CreateLoad2(kv_struct_type->getPointerTo(), get_pointer_to_key_value_pairs_using_type(key_asr_type, value_asr_type, dict));
        llvm::Value* key_value_pair_linked_list = llvm_utils->create_ptr_gep2(dict_Type, key_value_pairs, key_hash);
        llvm::Value* key_mask = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_keymask(key_asr_type, value_asr_type, dict));
        this->resolve_collision(dict_expr, capacity, key_hash, key, key_value_pair_linked_list,
                                kv_struct_type, key_mask, module, key_asr_type);
        std::pair<std::string, std::string> llvm_key = std::make_pair(
            ASRUtils::get_type_code(key_asr_type),
            ASRUtils::get_type_code(value_asr_type)
        );
        llvm::Type* value_type = std::get<2>(typecode2dicttype[llvm_key]).second;
        tmp_value_ptr = llvm_utils->CreateAlloca(value_type);
        llvm::Value* key_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context), llvm_utils->create_ptr_gep2(dict_Type, key_mask, key_hash));
        llvm::Value* does_kv_exists = builder->CreateICmpEQ(key_mask_value,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)));
        does_kv_exists = builder->CreateAnd(does_kv_exists,
            builder->CreateICmpNE(llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), chain_itr),
            llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()))
        );

        llvm_utils->create_if_else(does_kv_exists, [&]() {
            llvm::Value* kv_struct_i8 = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), chain_itr);
            llvm::Value* kv_struct = builder->CreateBitCast(kv_struct_i8, kv_struct_type->getPointerTo());
            llvm::Value* value = llvm_utils->CreateLoad2(value_type, llvm_utils->create_gep2(kv_struct_type, kv_struct, 1));
            LLVM::CreateStore(*builder, value, tmp_value_ptr);
        }, [&]() {
            LLVM::CreateStore(*builder, llvm_utils->CreateLoad2(value_type, def_value), tmp_value_ptr);
        });
        return tmp_value_ptr;
    }

    llvm::Value* LLVMDictInterface::get_string_hash(llvm::Value* capacity, llvm::Value* key) {
        // Polynomial rolling hash function for strings
        // Should be removable
        llvm::Value* null_char = llvm::ConstantInt::get(llvm::Type::getInt8Ty(context),
                                                        llvm::APInt(8, '\0'));
        llvm::Value* p = llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 31));
        llvm::Value* m = llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 100000009));
        hash_value = llvm_utils->CreateAlloca(llvm::Type::getInt64Ty(context), nullptr, "hash_value");
        hash_iter = llvm_utils->CreateAlloca(llvm::Type::getInt64Ty(context), nullptr, "hash_iter");
        polynomial_powers = llvm_utils->CreateAlloca(llvm::Type::getInt64Ty(context), nullptr, "p_pow");
        LLVM::CreateStore(*builder,
            llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 0)),
            hash_value);
        LLVM::CreateStore(*builder,
            llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 1)),
            polynomial_powers);
        LLVM::CreateStore(*builder,
            llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 0)),
            hash_iter);
        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value* i = llvm_utils->CreateLoad2(llvm::Type::getInt64Ty(context), hash_iter);
            llvm::Value* c = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context), llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), key, i));
            llvm::Value *cond = builder->CreateICmpNE(c, null_char);
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            // for c in key:
            //     hash_value = (hash_value + (ord(c) + 1) * p_pow) % m
            //     p_pow = (p_pow * p) % m
            llvm::Value* i = llvm_utils->CreateLoad2(llvm::Type::getInt64Ty(context), hash_iter);
            llvm::Value* c = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context), llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), key, i));
            llvm::Value* p_pow = llvm_utils->CreateLoad2(llvm::Type::getInt64Ty(context), polynomial_powers);
            llvm::Value* hash = llvm_utils->CreateLoad2(llvm::Type::getInt64Ty(context), hash_value);
            c = builder->CreateZExt(c, llvm::Type::getInt64Ty(context));
            c = builder->CreateAdd(c, llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 1)));
            c = builder->CreateMul(c, p_pow);
            c = builder->CreateSRem(c, m);
            hash = builder->CreateAdd(hash, c);
            hash = builder->CreateSRem(hash, m);
            LLVM::CreateStore(*builder, hash, hash_value);
            p_pow = builder->CreateMul(p_pow, p);
            p_pow = builder->CreateSRem(p_pow, m);
            LLVM::CreateStore(*builder, p_pow, polynomial_powers);
            i = builder->CreateAdd(i, llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 1)));
            LLVM::CreateStore(*builder, i, hash_iter);
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);
        llvm::Value* hash = llvm_utils->CreateLoad2(llvm::Type::getInt64Ty(context), hash_value);
        hash = builder->CreateTrunc(hash, llvm::Type::getInt32Ty(context));
        return builder->CreateSRem(hash, capacity);
    }

    llvm::Value* LLVMDictInterface::get_descriptor_string_hash(llvm::Value* capacity, llvm::Value* key, ASR::String_t* type) {
        // Polynomial rolling hash function for strings
        llvm::Value* str_data, *str_len;

        if (key->getType() == llvm_utils->string_descriptor) {
            llvm::Value* tmp = llvm_utils->CreateAlloca(llvm_utils->string_descriptor);
            builder->CreateStore(key, tmp);
            key = tmp;
        }

        std::tie(str_data, str_len) = llvm_utils->get_string_length_data(type, key);

        llvm::Value* p = llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 31));
        llvm::Value* m = llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 100000009));
        hash_value = llvm_utils->CreateAlloca(llvm::Type::getInt64Ty(context), nullptr, "hash_value");
        hash_iter = llvm_utils->CreateAlloca(llvm::Type::getInt64Ty(context), nullptr, "hash_iter");
        polynomial_powers = llvm_utils->CreateAlloca(llvm::Type::getInt64Ty(context), nullptr, "p_pow");
        LLVM::CreateStore(*builder,
            llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 0)),
            hash_value);
        LLVM::CreateStore(*builder,
            llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 1)),
            polynomial_powers);
        LLVM::CreateStore(*builder,
            llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 0)),
            hash_iter);
        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value* i = llvm_utils->CreateLoad2(llvm::Type::getInt64Ty(context), hash_iter);
            llvm::Value *cond = builder->CreateICmpSLT(i, str_len);
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            // for c in key:
            //     hash_value = (hash_value + (ord(c) + 1) * p_pow) % m
            //     p_pow = (p_pow * p) % m
            llvm::Value* i = llvm_utils->CreateLoad2(llvm::Type::getInt64Ty(context), hash_iter);
            llvm::Value* c = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context),
                                                    llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), str_data, i));
            llvm::Value* p_pow = llvm_utils->CreateLoad2(llvm::Type::getInt64Ty(context), polynomial_powers);
            llvm::Value* hash = llvm_utils->CreateLoad2(llvm::Type::getInt64Ty(context), hash_value);
            c = builder->CreateZExt(c, llvm::Type::getInt64Ty(context));
            c = builder->CreateAdd(c, llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 1)));
            c = builder->CreateMul(c, p_pow);
            c = builder->CreateSRem(c, m);
            hash = builder->CreateAdd(hash, c);
            hash = builder->CreateSRem(hash, m);
            LLVM::CreateStore(*builder, hash, hash_value);
            p_pow = builder->CreateMul(p_pow, p);
            p_pow = builder->CreateSRem(p_pow, m);
            LLVM::CreateStore(*builder, p_pow, polynomial_powers);
            i = builder->CreateAdd(i, llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 1)));
            LLVM::CreateStore(*builder, i, hash_iter);
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);
        llvm::Value* hash = llvm_utils->CreateLoad2(llvm::Type::getInt64Ty(context), hash_value);
        hash = builder->CreateTrunc(hash, llvm::Type::getInt32Ty(context));
        return builder->CreateSRem(hash, capacity);
    }

    llvm::Value* LLVMDictInterface::get_key_hash(llvm::Value* capacity, llvm::Value* key,
        ASR::ttype_t* key_asr_type, llvm::Module* module) {
        // Write specialised hash functions for intrinsic types
        // This is to avoid unnecessary calls to C-runtime and do
        // as much as possible in LLVM directly.
        switch( key_asr_type->type ) {
            case ASR::ttypeType::Integer: {
                // Simple modulo with the capacity of the dict.
                // We can update it later to do a better hash function
                // which produces lesser collisions.

                llvm::Value* int_hash = builder->CreateZExtOrTrunc(
                    builder->CreateURem(key,
                    builder->CreateZExtOrTrunc(capacity, key->getType())),
                    capacity->getType()
                );
                return int_hash;
            }
            case ASR::ttypeType::String: {
                if (ASR::down_cast<ASR::String_t>(key_asr_type)->m_len_kind == ASR::string_length_kindType::DeferredLength)
                    return get_descriptor_string_hash(capacity, key, ASR::down_cast<ASR::String_t>(key_asr_type));
                else
                    return get_string_hash(capacity, key);
            }
            case ASR::ttypeType::Tuple: {
                llvm::Value* tuple_hash = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), llvm::APInt(32, 0));
                ASR::Tuple_t* asr_tuple = ASR::down_cast<ASR::Tuple_t>(key_asr_type);
                for( size_t i = 0; i < asr_tuple->n_type; i++ ) {
                    llvm::Value* llvm_tuple_i = llvm_utils->tuple_api->read_item(key, asr_tuple, i,
                                                    LLVM::is_llvm_struct(asr_tuple->m_type[i]));
                    tuple_hash = builder->CreateAdd(tuple_hash, get_key_hash(capacity, llvm_tuple_i,
                                                                             asr_tuple->m_type[i], module));
                    tuple_hash = builder->CreateSRem(tuple_hash, capacity);
                }
                return tuple_hash;
            }
            case ASR::ttypeType::Logical: {
                // (int32_t)key % capacity
                // modulo is required for the case when dict has a single key, `True`
                llvm::Value* key_i32 = builder->CreateZExt(key, llvm::Type::getInt32Ty(context));
                llvm::Value* logical_hash = builder->CreateZExtOrTrunc(
                    builder->CreateURem(key_i32,
                    builder->CreateZExtOrTrunc(capacity, key_i32->getType())),
                    capacity->getType()
                );
                return logical_hash;
            }
            case ASR::ttypeType::Allocatable: {
                if (!ASRUtils::is_allocatable_descriptor_string(key_asr_type))
                    throw LCompilersException("Hashing non-string allocatables are not supported yet.");

                return get_key_hash(capacity, key, ASRUtils::type_get_past_allocatable(key_asr_type), module);
            }
            default: {
                throw LCompilersException("Hashing " + ASRUtils::type_to_str_python_expr(key_asr_type, nullptr) +
                                          " isn't implemented yet.");
            }
        }
    }

    void LLVMDict::rehash(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Module* module,
        ASR::ttype_t* key_asr_type,
        ASR::ttype_t* value_asr_type) {

        std::string key_type_code = ASRUtils::get_type_code(key_asr_type);
        std::string value_type_code = ASRUtils::get_type_code(value_asr_type);

        std::pair<std::string, std::string> dict_type_key = std::make_pair(key_type_code, value_type_code);
        llvm::Type* key_llvm_type = std::get<2>(typecode2dicttype[dict_type_key]).first;
        llvm::Type* value_llvm_type = std::get<2>(typecode2dicttype[dict_type_key]).second;
        int32_t key_type_size = std::get<1>(typecode2dicttype[dict_type_key]).first;
        int32_t value_type_size = std::get<1>(typecode2dicttype[dict_type_key]).second;

        llvm::Value* capacity_ptr = get_pointer_to_capacity_using_type(key_asr_type, value_asr_type, dict);
        llvm::Value* old_capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), capacity_ptr);
        llvm::Value* capacity = builder->CreateMul(old_capacity, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                                                       llvm::APInt(32, 2)));
        capacity = builder->CreateAdd(capacity, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                                                       llvm::APInt(32, 1)));
        LLVM::CreateStore(*builder, capacity, capacity_ptr);

        llvm::Type* dict_Type = get_dict_type(key_type_code, value_type_code, 0, 0, key_llvm_type, value_llvm_type);
        llvm::Value* key_list = get_key_list(dict_Type, dict);
        llvm::Value* new_key_list = llvm_utils->CreateAlloca(llvm_utils->list_api->get_list_type(key_llvm_type,
                                                          key_type_code, key_type_size));
        llvm_utils->list_api->list_init(key_type_code, new_key_list, module, capacity, capacity);

        llvm::Value* value_list = get_value_list(dict_Type, dict);
        llvm::Value* new_value_list = llvm_utils->CreateAlloca(llvm_utils->list_api->get_list_type(value_llvm_type,
                                                            value_type_code, value_type_size));
        llvm_utils->list_api->list_init(value_type_code, new_value_list, module, capacity, capacity);

        llvm::Value* key_mask = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(),
                                                        get_pointer_to_keymask(key_asr_type, value_asr_type, dict));
        llvm::DataLayout data_layout(module->getDataLayout());
        size_t mask_size = data_layout.getTypeAllocSize(llvm::Type::getInt8Ty(context));
        llvm::Value* llvm_mask_size = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                            llvm::APInt(32, mask_size));
        llvm::Value* new_key_mask = LLVM::lfortran_calloc(context, *module, *builder, capacity,
                                                          llvm_mask_size);

        llvm::Value* current_capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                                get_pointer_to_capacity_using_type(key_asr_type, value_asr_type, dict));
        idx_ptr = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
            llvm::APInt(32, 0)), idx_ptr);

        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value *cond = builder->CreateICmpSGT(old_capacity, llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), idx_ptr));
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* idx = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), idx_ptr);
            llvm::Function *fn = builder->GetInsertBlock()->getParent();
            llvm::BasicBlock *thenBB = llvm::BasicBlock::Create(context, "then", fn);
            llvm::BasicBlock *elseBB = llvm::BasicBlock::Create(context, "else");
            llvm::BasicBlock *mergeBB = llvm::BasicBlock::Create(context, "ifcont");
            llvm::Value* is_key_set = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context),
                                                              llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context),
                                                                                         key_mask, idx));
            is_key_set = builder->CreateICmpNE(is_key_set,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 0)));
            builder->CreateCondBr(is_key_set, thenBB, elseBB);
            builder->SetInsertPoint(thenBB);
            {
                llvm::Value* key = llvm_utils->list_api->read_item_using_ttype(key_asr_type, key_list, idx,
                        false, module, LLVM::is_llvm_struct(key_asr_type) ||
                                       ASRUtils::is_allocatable_descriptor_string(key_asr_type));
                llvm::Value* value = llvm_utils->list_api->read_item_using_ttype(value_asr_type, value_list,
                    idx, false, module, LLVM::is_llvm_struct(value_asr_type) ||
                                       ASRUtils::is_allocatable_descriptor_string(value_asr_type));

                llvm::Value* key_hash = get_key_hash(current_capacity, key, key_asr_type, module);
                this->resolve_collision(dict_expr, current_capacity, key_hash, key, new_key_list,
                               new_key_mask, module, key_asr_type);
                llvm::Value* pos = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr);
                llvm::Value* key_dest = llvm_utils->list_api->read_item_using_ttype(key_asr_type,
                                                new_key_list, pos, false, module, true);
                llvm_utils->deepcopy(nullptr, key, key_dest, key_asr_type, key_asr_type, module);
                llvm::Value* value_dest = llvm_utils->list_api->read_item_using_ttype(value_asr_type,
                                                new_value_list, pos, false, module, true);
                llvm_utils->deepcopy(dict_expr, value, value_dest, value_asr_type, value_asr_type, module);

                llvm::Value* linear_prob_happened = builder->CreateICmpNE(key_hash, pos);
                llvm::Value* set_max_2 = builder->CreateSelect(linear_prob_happened,
                    llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 2)),
                    llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)));
                LLVM::CreateStore(*builder, set_max_2, llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context),
                                                                                   new_key_mask, key_hash));
                LLVM::CreateStore(*builder, set_max_2, llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context),
                                                                                   new_key_mask, pos));
            }
            builder->CreateBr(mergeBB);

            llvm_utils->start_new_block(elseBB);
            llvm_utils->start_new_block(mergeBB);
            idx = builder->CreateAdd(idx, llvm::ConstantInt::get(
                    llvm::Type::getInt32Ty(context), llvm::APInt(32, 1)));
            LLVM::CreateStore(*builder, idx, idx_ptr);
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);

        // TODO: Free key_list, value_list and key_mask
        llvm_utils->list_api->free_data_using_type(key_type_code, key_list, module);
        llvm_utils->list_api->free_data_using_type(value_type_code, value_list, module);
        llvm_utils->lfortran_free(key_mask);
        LLVM::CreateStore(*builder, llvm_utils->CreateLoad2(llvm_utils->list_api->get_list_type(nullptr, key_type_code, 0),
                                new_key_list), key_list);
        LLVM::CreateStore(*builder, llvm_utils->CreateLoad2(llvm_utils->list_api->get_list_type(nullptr, value_type_code, 0),
                                new_value_list), value_list);
        LLVM::CreateStore(*builder, new_key_mask, get_pointer_to_keymask(key_asr_type, value_asr_type, dict));
    }

    void LLVMDictSeparateChaining::rehash(
        [[maybe_unused]] ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Module* module,
        ASR::ttype_t* key_asr_type,
        ASR::ttype_t* value_asr_type) {
        old_capacity = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        old_occupancy = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        old_number_of_buckets_filled = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        idx_ptr = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        old_key_value_pairs = llvm_utils->CreateAlloca(llvm::Type::getInt8Ty(context)->getPointerTo());
        old_key_mask = llvm_utils->CreateAlloca(llvm::Type::getInt8Ty(context)->getPointerTo());
        llvm::Type* dict_type = get_dict_type(ASRUtils::get_type_code(key_asr_type), ASRUtils::get_type_code(value_asr_type), 0, 0, nullptr, nullptr);
        llvm::Type* kv_pair_type = get_key_value_pair_type(key_asr_type, value_asr_type);
        llvm::Value* capacity_ptr = get_pointer_to_capacity(dict_type, dict);
        llvm::Value* occupancy_ptr = get_pointer_to_occupancy(dict_type, dict);
        llvm::Value* number_of_buckets_filled_ptr = get_pointer_to_number_of_filled_buckets_using_type(key_asr_type, value_asr_type, dict);

        llvm::Value* old_capacity_value = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), capacity_ptr);
        LLVM::CreateStore(*builder, old_capacity_value, old_capacity);
        LLVM::CreateStore(*builder,
            llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), occupancy_ptr),
            old_occupancy
        );
        LLVM::CreateStore(*builder,
            llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), number_of_buckets_filled_ptr),
            old_number_of_buckets_filled
        );
        llvm::Value* old_key_mask_value = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_keymask(key_asr_type, value_asr_type, dict));


        llvm::Value* old_key_value_pairs_value = llvm_utils->CreateLoad2(kv_pair_type->getPointerTo(),
                                                            get_pointer_to_key_value_pairs_using_type(key_asr_type, value_asr_type, dict));
        old_key_value_pairs_value = builder->CreateBitCast(old_key_value_pairs_value, llvm::Type::getInt8Ty(context)->getPointerTo());
        LLVM::CreateStore(*builder, old_key_mask_value, old_key_mask);
        LLVM::CreateStore(*builder, old_key_value_pairs_value, old_key_value_pairs);

        llvm::Value* capacity = builder->CreateMul(old_capacity_value, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                                                       llvm::APInt(32, 3)));
        capacity = builder->CreateAdd(capacity, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                                                       llvm::APInt(32, 1)));
        dict_init_given_initial_capacity(key_asr_type, value_asr_type, dict, module, capacity);
        llvm::Function *fn = builder->GetInsertBlock()->getParent();
        llvm::BasicBlock *thenBB_rehash = llvm::BasicBlock::Create(context, "then", fn);
        llvm::BasicBlock *elseBB_rehash = llvm::BasicBlock::Create(context, "else");
        llvm::BasicBlock *mergeBB_rehash = llvm::BasicBlock::Create(context, "ifcont");
        llvm::Value* rehash_flag = llvm_utils->CreateLoad2(
            llvm::Type::getInt1Ty(context), get_pointer_to_rehash_flag_using_type(key_asr_type, value_asr_type, dict));
        builder->CreateCondBr(rehash_flag, thenBB_rehash, elseBB_rehash);
        builder->SetInsertPoint(thenBB_rehash);
        old_key_value_pairs_value = llvm_utils->CreateLoad2(kv_pair_type->getPointerTo(), old_key_value_pairs);
        old_key_value_pairs_value = builder->CreateBitCast(old_key_value_pairs_value,
            get_key_value_pair_type(key_asr_type, value_asr_type)->getPointerTo());
        old_key_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), old_key_mask);
        old_capacity_value = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), old_capacity);
        capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_capacity(dict_type, dict));
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), llvm::APInt(32, 0)), idx_ptr);
        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value *cond = builder->CreateICmpSGT(
                                        old_capacity_value,
                                        llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), idx_ptr));
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* itr = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), idx_ptr);
            llvm::Value* key_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context),
                llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), old_key_mask_value, itr));
            llvm::Value* is_key_set = builder->CreateICmpEQ(key_mask_value,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)));

            llvm_utils->create_if_else(is_key_set, [&]() {
                llvm::Value* srci = llvm_utils->create_ptr_gep2(kv_pair_type, old_key_value_pairs_value, itr);
                write_key_value_pair_linked_list(nullptr, srci, dict, capacity, key_asr_type, value_asr_type, module);
            }, [=]() {
            });
            llvm::Value* tmp = builder->CreateAdd(
                        itr,
                        llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
            LLVM::CreateStore(*builder, tmp, idx_ptr);
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);
        // Free old arrays after re-inserting all entries into the new arrays
        llvm_utils->lfortran_free(
            llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), old_key_value_pairs));
        llvm_utils->lfortran_free(
            llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), old_key_mask));
        builder->CreateBr(mergeBB_rehash);
        llvm_utils->start_new_block(elseBB_rehash);
        {
            // Free new arrays allocated by dict_init_given_initial_capacity
            // before restoring old arrays
            llvm::Value* new_kvp = llvm_utils->CreateLoad2(
                kv_pair_type->getPointerTo(),
                get_pointer_to_key_value_pairs_using_type(key_asr_type, value_asr_type, dict));
            llvm_utils->lfortran_free(new_kvp);
            llvm::Value* new_key_mask = llvm_utils->CreateLoad2(
                llvm::Type::getInt8Ty(context)->getPointerTo(),
                get_pointer_to_keymask(key_asr_type, value_asr_type, dict));
            llvm_utils->lfortran_free(new_key_mask);
            LLVM::CreateStore(*builder,
                llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), old_capacity),
                get_pointer_to_capacity(dict_type, dict)
            );
            LLVM::CreateStore(*builder,
                llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), old_occupancy),
                get_pointer_to_occupancy(dict_type, dict)
            );
            LLVM::CreateStore(*builder,
                llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), old_number_of_buckets_filled),
                get_pointer_to_number_of_filled_buckets_using_type(key_asr_type, value_asr_type, dict)
            );
            LLVM::CreateStore(
                *builder,
                builder->CreateBitCast(
                    llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), old_key_value_pairs),
                    get_key_value_pair_type(key_asr_type, value_asr_type)->getPointerTo()),
                get_pointer_to_key_value_pairs_using_type(key_asr_type, value_asr_type, dict));
            LLVM::CreateStore(*builder,
                              llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), old_key_mask),
                              get_pointer_to_keymask(key_asr_type, value_asr_type, dict));
        }
        llvm_utils->start_new_block(mergeBB_rehash);
    }

    void LLVMDict::rehash_all_at_once_if_needed(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Module* module,
        ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type) {
        /**
         * C++ equivalent:
         *
         * // this condition will be true with 0 capacity too
         * rehash_condition = 5 * occupancy >= 3 * capacity;
         * if( rehash_condition ) {
         *     rehash();
         * }
         *
         */

        std::string key_type_code = ASRUtils::get_type_code(key_asr_type);
        std::string value_type_code = ASRUtils::get_type_code(value_asr_type);

        llvm::Value* occupancy = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                                         get_pointer_to_occupancy_using_type(key_asr_type, value_asr_type, dict));
        llvm::Value* capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                                        get_pointer_to_capacity_using_type(key_asr_type, value_asr_type, dict));
        // Threshold hash is chosen from https://en.wikipedia.org/wiki/Hash_table#Load_factor
        // occupancy / capacity >= 0.6 is same as 5 * occupancy >= 3 * capacity
        llvm::Value* occupancy_times_5 = builder->CreateMul(occupancy, llvm::ConstantInt::get(
                                llvm::Type::getInt32Ty(context), llvm::APInt(32, 5)));
        llvm::Value* capacity_times_3 = builder->CreateMul(capacity, llvm::ConstantInt::get(
                                llvm::Type::getInt32Ty(context), llvm::APInt(32, 3)));
        llvm_utils->create_if_else(builder->CreateICmpSGE(occupancy_times_5,
                                    capacity_times_3), [&]() {
            rehash(dict_expr, dict, module, key_asr_type, value_asr_type);
        }, []() {});
    }

    void LLVMDictSeparateChaining::rehash_all_at_once_if_needed(
        ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Module* module,
        ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type) {

        /**
         * C++ equivalent:
         *
         * // this condition will be true with 0 buckets_filled too
         * rehash_condition = rehash_flag && (occupancy >= 2 * buckets_filled);
         * if( rehash_condition ) {
         *     rehash();
         * }
         *
         */
        std::string key_type_code = ASRUtils::get_type_code(key_asr_type);
        std::string value_type_code = ASRUtils::get_type_code(value_asr_type);
        llvm::Type* dict_type = get_dict_type(key_type_code, value_type_code, 0, 0, nullptr, nullptr);
        llvm::Value* occupancy = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_occupancy(dict_type, dict));
        llvm::Value* buckets_filled = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_number_of_filled_buckets_using_type(key_asr_type, value_asr_type, dict));
        llvm::Value* rehash_condition = llvm_utils->CreateLoad2(
            llvm::Type::getInt1Ty(context), get_pointer_to_rehash_flag_using_type(key_asr_type, value_asr_type, dict));
        llvm::Value* buckets_filled_times_2 = builder->CreateMul(buckets_filled, llvm::ConstantInt::get(
                                llvm::Type::getInt32Ty(context), llvm::APInt(32, 2)));
        rehash_condition = builder->CreateAnd(rehash_condition,
            builder->CreateICmpSGE(occupancy, buckets_filled_times_2));
        llvm_utils->create_if_else(rehash_condition, [&]() {
            rehash(dict_expr, dict, module, key_asr_type, value_asr_type);
        }, [=]() {
        });
    }

    void LLVMDictInterface::write_item(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key,
                              llvm::Value* value, llvm::Module* module,
                              ASR::ttype_t* key_asr_type, ASR::ttype_t* value_asr_type) {

        std::string key_type_code = ASRUtils::get_type_code(key_asr_type);
        std::string value_type_code = ASRUtils::get_type_code(value_asr_type);

        rehash_all_at_once_if_needed(dict_expr, dict, module, key_asr_type, value_asr_type);
        llvm::Value* current_capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                 get_pointer_to_capacity_using_type(key_asr_type, value_asr_type, dict));
        llvm::Value* key_hash = get_key_hash(current_capacity, key, key_asr_type, module);
        this->resolve_collision_for_write(dict_expr, dict, key_hash, key, value, module,
                                          key_asr_type, value_asr_type);
        // A second rehash ensures that the threshold is not breached at any point.
        // It can be shown mathematically that rehashing twice would only occur for small dictionaries,
        // for example, for threshold set in linear probing, it occurs only when len(dict) <= 2
        rehash_all_at_once_if_needed(dict_expr, dict, module, key_asr_type, value_asr_type);
    }

    llvm::Value* LLVMDict::read_item(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key,
                             llvm::Module* module, ASR::Dict_t* dict_type, bool enable_bounds_checking,
                             bool get_pointer) {

        std::string key_type_code = ASRUtils::get_type_code(dict_type->m_key_type);
        std::string value_type_code = ASRUtils::get_type_code(dict_type->m_value_type);

        std::pair<std::string, std::string> llvm_key = std::make_pair(key_type_code, value_type_code);
        llvm::Type* value_type = std::get<2>(typecode2dicttype[llvm_key]).second;
        llvm::Value* current_capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                            get_pointer_to_capacity_using_type(
                                                    dict_type->m_key_type, dict_type->m_value_type, dict));
        llvm::Value* key_hash = get_key_hash(current_capacity, key, dict_type->m_key_type, module);
        llvm::Value* value_ptr;
        if (enable_bounds_checking) {
            value_ptr = this->resolve_collision_for_read_with_bound_check(dict_expr, dict, key_hash, key, module,
                                                                  dict_type->m_key_type, dict_type->m_value_type);
        } else {
            value_ptr = this->resolve_collision_for_read(dict_expr, dict, key_hash, key, module,
                                                                  dict_type->m_key_type, dict_type->m_value_type);
        }
        if( get_pointer ) {
            return value_ptr;
        }
        return llvm_utils->CreateLoad2(value_type, value_ptr);
    }

    llvm::Value* LLVMDict::get_item(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key,
                             llvm::Module* module, ASR::Dict_t* dict_type, llvm::Value* def_value,
                             bool get_pointer) {
        std::string key_type_code = ASRUtils::get_type_code(dict_type->m_key_type);
        std::string value_type_code = ASRUtils::get_type_code(dict_type->m_value_type);
        llvm::Value* current_capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                     get_pointer_to_capacity_using_type(
                                         dict_type->m_key_type, dict_type->m_value_type, dict));
        llvm::Value* key_hash = get_key_hash(current_capacity, key, dict_type->m_key_type, module);
        llvm::Value* value_ptr = this->resolve_collision_for_read_with_default(dict_expr, dict, key_hash, key, module,
                                                                  dict_type->m_key_type, dict_type->m_value_type,
                                                                  def_value);
        if( get_pointer ) {
            return value_ptr;
        }
        llvm::Type* value_type = llvm_utils->get_type_from_ttype_t_util(dict_expr, dict_type->m_value_type, module);
        return llvm_utils->CreateLoad2(value_type, value_ptr);
    }

    llvm::Value* LLVMDictSeparateChaining::read_item(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key,
        llvm::Module* module, ASR::Dict_t* dict_type, bool enable_bounds_checking, bool get_pointer) {
        std::pair<std::string, std::string> llvm_key = std::make_pair(
            ASRUtils::get_type_code(dict_type->m_key_type),
            ASRUtils::get_type_code(dict_type->m_value_type)
        );
        llvm::Value* current_capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                                    get_pointer_to_capacity_using_type(
                                                        dict_type->m_key_type, dict_type->m_value_type, dict));
        llvm::Value* key_hash = get_key_hash(current_capacity, key, dict_type->m_key_type, module);
        llvm::Value* value_ptr;
        if (enable_bounds_checking) {
            value_ptr = this->resolve_collision_for_read_with_bound_check(dict_expr, dict, key_hash, key, module,
                                                                  dict_type->m_key_type, dict_type->m_value_type);
        } else {
            value_ptr = this->resolve_collision_for_read(dict_expr, dict, key_hash, key, module,
                                                                  dict_type->m_key_type, dict_type->m_value_type);
        }
        llvm::Type* value_type = std::get<2>(typecode2dicttype[llvm_key]).second;
        value_ptr = builder->CreateBitCast(value_ptr, value_type->getPointerTo());
        if( get_pointer ) {
            return value_ptr;
        }
        return llvm_utils->CreateLoad2(value_type, value_ptr);
    }

    llvm::Value* LLVMDictSeparateChaining::get_item(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key,
        llvm::Module* module, ASR::Dict_t* dict_type, llvm::Value* def_value, bool get_pointer) {
        llvm::Type* dict_Type = get_dict_type(ASRUtils::get_type_code(dict_type->m_key_type), ASRUtils::get_type_code(dict_type->m_value_type), 0, 0, nullptr, nullptr);
        llvm::Value* current_capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_capacity(dict_Type, dict));
        llvm::Value* key_hash = get_key_hash(current_capacity, key, dict_type->m_key_type, module);
        llvm::Value* value_ptr = this->resolve_collision_for_read_with_default(dict_expr, dict, key_hash, key, module,
                                                                  dict_type->m_key_type, dict_type->m_value_type,
                                                                  def_value);
        std::pair<std::string, std::string> llvm_key = std::make_pair(
            ASRUtils::get_type_code(dict_type->m_key_type),
            ASRUtils::get_type_code(dict_type->m_value_type)
        );
        llvm::Type* value_type = std::get<2>(typecode2dicttype[llvm_key]).second;
        value_ptr = builder->CreateBitCast(value_ptr, value_type->getPointerTo());
        if( get_pointer ) {
            return value_ptr;
        }
        return llvm_utils->CreateLoad2(value_type, value_ptr);
    }

    llvm::Value* LLVMDict::pop_item(ASR::expr_t* dict_expr, llvm::Value* dict, llvm::Value* key,
        llvm::Module* module, ASR::Dict_t* dict_type,
        bool get_pointer) {
        /**
         * C++ equivalent:
         *
         * resolve_collision_for_read_with_bound_check(key);  // modifies pos
         * key_mask[pos] = 3;    // tombstone marker
         * occupancy -= 1;
         */

        std::string key_type_code = ASRUtils::get_type_code(dict_type->m_key_type);
        std::string value_type_code = ASRUtils::get_type_code(dict_type->m_value_type);
        llvm::Value* current_capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                                                get_pointer_to_capacity_using_type(
                                                                    dict_type->m_key_type, dict_type->m_value_type, dict));
        llvm::Value* key_hash = get_key_hash(current_capacity, key, dict_type->m_key_type, module);
        llvm::Value* value_ptr = this->resolve_collision_for_read_with_bound_check(dict_expr, dict, key_hash, key, module,
                                                                  dict_type->m_key_type, dict_type->m_value_type);
        llvm::Value* pos = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr);
        llvm::Value* key_mask = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_keymask(dict_type->m_key_type, dict_type->m_value_type, dict));
        llvm::Value* key_mask_i = llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), key_mask, pos);
        llvm::Value* tombstone_marker = llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 3));
        LLVM::CreateStore(*builder, tombstone_marker, key_mask_i);
        llvm::Type* dict_type_llvm = get_dict_type(key_type_code, value_type_code, 0, 0, nullptr, nullptr);
        llvm::Value* occupancy_ptr = get_pointer_to_occupancy(dict_type_llvm, dict);
        llvm::Value* occupancy = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), occupancy_ptr);
        occupancy = builder->CreateSub(occupancy, llvm::ConstantInt::get(
                        llvm::Type::getInt32Ty(context), llvm::APInt(32, 1)));
        LLVM::CreateStore(*builder, occupancy, occupancy_ptr);
        llvm::Type* value_type = llvm_utils->get_type_from_ttype_t_util(nullptr, dict_type->m_value_type, module);

        if( get_pointer ) {
            llvm::Value* return_ptr = llvm_utils->CreateAlloca(value_type);
            LLVM::CreateStore(*builder, llvm_utils->CreateLoad2(value_type, value_ptr), return_ptr);
            return return_ptr;
        }

        return llvm_utils->CreateLoad2(value_type, value_ptr);
    }

    llvm::Value* LLVMDictSeparateChaining::pop_item(ASR::expr_t* dict_expr,
        llvm::Value* dict, llvm::Value* key,
        llvm::Module* module, ASR::Dict_t* dict_type,
        bool get_pointer) {
        /**
         * C++ equivalent:
         *
         * // modifies chain_itr and chain_itr_prev
         * resolve_collision_for_read_with_bound_check(key);
         *
         * if(chain_itr_prev != nullptr) {
         *     chain_itr_prev[2] = chain_itr[2]; // next
         * }
         * else {
         *     // head of linked list removed
         *     if( chain_itr[2] == nullptr ) {
         *         // this linked list is now empty
         *         key_mask[key_hash] = 0;
         *         num_buckets_filled--;
         *     }
         *     else {
         *         // not empty yet
         *         key_value_pairs[key_hash] = chain_itr[2];
         *     }
         * }
         *
         * occupancy--;
         *
         */
        llvm::Type* dict_type_llvm = get_dict_type(ASRUtils::get_type_code(dict_type->m_key_type), ASRUtils::get_type_code(dict_type->m_value_type), 0, 0, nullptr, nullptr);
        llvm::Value* current_capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_capacity(dict_type_llvm, dict));
        llvm::Value* key_hash = get_key_hash(current_capacity, key, dict_type->m_key_type, module);
        llvm::Value* value_ptr = this->resolve_collision_for_read_with_bound_check(dict_expr, dict, key_hash, key, module,
                                                                  dict_type->m_key_type, dict_type->m_value_type);
        std::pair<std::string, std::string> llvm_key = std::make_pair(
            ASRUtils::get_type_code(dict_type->m_key_type),
            ASRUtils::get_type_code(dict_type->m_value_type)
        );
        llvm::Type* value_type = std::get<2>(typecode2dicttype[llvm_key]).second;
        value_ptr = builder->CreateBitCast(value_ptr, value_type->getPointerTo());
        llvm::Value* prev = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), chain_itr_prev);
        llvm::Value* found = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), chain_itr);
        llvm::Type* kv_struct_type = get_key_value_pair_type(dict_type->m_key_type, dict_type->m_value_type);
        found = builder->CreateBitCast(found, kv_struct_type->getPointerTo());
        llvm::Value* found_next = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), llvm_utils->create_gep2(kv_struct_type, found, 2));

        llvm_utils->create_if_else(builder->CreateICmpNE(prev,
                        llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo())), [&]() {
            prev = builder->CreateBitCast(prev, kv_struct_type->getPointerTo());
            LLVM::CreateStore(*builder, found_next, llvm_utils->create_gep2(kv_struct_type, prev, 2));
        }, [&]() {
            llvm_utils->create_if_else(builder->CreateICmpEQ(found_next,
                        llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo())), [&]() {
                llvm::Value* key_mask = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(),
                                                                get_pointer_to_keymask(dict_type->m_key_type, dict_type->m_value_type, dict));
                LLVM::CreateStore(
                    *builder,
                    llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 0)),
                    llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), key_mask, key_hash)
                );
                llvm::Value* num_buckets_filled_ptr = get_pointer_to_number_of_filled_buckets_using_type(dict_type->m_key_type, dict_type->m_value_type, dict);
                llvm::Value* num_buckets_filled = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), num_buckets_filled_ptr);
                num_buckets_filled = builder->CreateSub(num_buckets_filled, llvm::ConstantInt::get(
                            llvm::Type::getInt32Ty(context), llvm::APInt(32, 1)));
                LLVM::CreateStore(*builder, num_buckets_filled, num_buckets_filled_ptr);
            }, [&]() {
                found_next = builder->CreateBitCast(found_next, kv_struct_type->getPointerTo());
                llvm::Value* key_value_pairs = llvm_utils->CreateLoad2(kv_struct_type->getPointerTo(),
                                                    get_pointer_to_key_value_pairs_using_type(dict_type->m_key_type, dict_type->m_value_type, dict));
                LLVM::CreateStore(*builder, llvm_utils->CreateLoad2(kv_struct_type, found_next),
                                    llvm_utils->create_ptr_gep2(kv_struct_type, key_value_pairs, key_hash));
            });
        });
        llvm::Value* occupancy_ptr = get_pointer_to_occupancy(dict_type_llvm, dict);
        llvm::Value* occupancy = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), occupancy_ptr);
        occupancy = builder->CreateSub(occupancy, llvm::ConstantInt::get(
                        llvm::Type::getInt32Ty(context), llvm::APInt(32, 1)));
        LLVM::CreateStore(*builder, occupancy, occupancy_ptr);

        if( get_pointer ) {
            std::string key_type_code = ASRUtils::get_type_code(dict_type->m_key_type);
            std::string value_type_code = ASRUtils::get_type_code(dict_type->m_value_type);
            llvm::Type* llvm_value_type = std::get<2>(typecode2dicttype[std::make_pair(
                key_type_code, value_type_code)]).second;
            llvm::Value* return_ptr = llvm_utils->CreateAlloca(llvm_value_type);
            LLVM::CreateStore(*builder, llvm_utils->CreateLoad2(value_type, value_ptr), return_ptr);
            return return_ptr;
        }

        return llvm_utils->CreateLoad2(value_type, value_ptr);
    }

    void LLVMDict::get_elements_list(ASR::expr_t* expr, llvm::Value* dict,
        llvm::Value* elements_list, ASR::ttype_t* key_asr_type,
        ASR::ttype_t* value_asr_type, llvm::Module* module,
        bool key_or_value) {

        /**
         * C++ equivalent:
         *
         * // key_or_value = 0 for keys, 1 for values
         *
         * idx = 0;
         *
         * while( capacity > idx ) {
         *     el = key_or_value_list[idx];
         *     key_mask_value = key_mask[idx];
         *
         *     is_key_skip = key_mask_value == 3;     // tombstone
         *     is_key_set = key_mask_value != 0;
         *     add_el = is_key_set && !is_key_skip;
         *     if( add_el ) {
         *         elements_list.append(el);
         *     }
         *
         *     idx++;
         * }
         *
         */

        std::string key_type_code = ASRUtils::get_type_code(key_asr_type);
        std::string value_type_code = ASRUtils::get_type_code(value_asr_type);
        llvm::Value* capacity = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context),
            get_pointer_to_capacity_using_type(key_asr_type, value_asr_type, dict));
        llvm::Value* key_mask = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context)->getPointerTo(),
            get_pointer_to_keymask(key_asr_type, value_asr_type, dict));
        llvm::Type* dict_type = get_dict_type(key_type_code, value_type_code, 0, 0, nullptr, nullptr);
        llvm::Value* el_list = key_or_value == 0 ? get_key_list(dict_type, dict) : get_value_list(dict_type, dict);
        ASR::ttype_t* el_asr_type = key_or_value == 0 ? key_asr_type : value_asr_type;

        idx_ptr = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
            llvm::APInt(32, 0)), idx_ptr);

        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value* cond = builder->CreateICmpSGT(
                capacity, llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), idx_ptr));
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* idx = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), idx_ptr);
            llvm::Value* key_mask_value = llvm_utils->CreateLoad2(
                llvm::Type::getInt8Ty(context), llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), key_mask, idx));
            llvm::Value* is_key_skip = builder->CreateICmpEQ(key_mask_value,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 3)));
            llvm::Value* is_key_set = builder->CreateICmpNE(key_mask_value,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 0)));

            llvm::Value* add_el = builder->CreateAnd(is_key_set,
                                            builder->CreateNot(is_key_skip));
            llvm_utils->create_if_else(add_el, [&]() {
                llvm::Value* el = llvm_utils->list_api->read_item_using_ttype(el_asr_type, el_list, idx,
                        false, module, LLVM::is_llvm_struct(el_asr_type) || ASRUtils::is_allocatable_descriptor_string(el_asr_type));
                llvm_utils->list_api->append(expr, elements_list, el,
                                             el_asr_type, module);
            }, [=]() {
            });

            idx = builder->CreateAdd(idx, llvm::ConstantInt::get(
                    llvm::Type::getInt32Ty(context), llvm::APInt(32, 1)));
            LLVM::CreateStore(*builder, idx, idx_ptr);
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);
    }

    void LLVMDictSeparateChaining::get_elements_list(ASR::expr_t* expr, llvm::Value* dict,
        llvm::Value* elements_list, ASR::ttype_t* key_asr_type,
        ASR::ttype_t* value_asr_type, llvm::Module* module,
        bool key_or_value) {
        idx_ptr = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        chain_itr = llvm_utils->CreateAlloca(llvm::Type::getInt8Ty(context)->getPointerTo());
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                            llvm::APInt(32, 0)), idx_ptr);
        llvm::Type* dict_type = get_dict_type(ASRUtils::get_type_code(key_asr_type), ASRUtils::get_type_code(value_asr_type), 0, 0, nullptr, nullptr);
        llvm::Value* capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_capacity(dict_type, dict));
        llvm::Value* key_mask = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_keymask(key_asr_type, value_asr_type, dict));
        llvm::Value* key_value_pairs = llvm_utils->CreateLoad2(get_key_value_pair_type(key_asr_type, value_asr_type)->getPointerTo(), get_pointer_to_key_value_pairs_using_type(key_asr_type, value_asr_type, dict));
        llvm::Type* kv_pair_type = get_key_value_pair_type(key_asr_type, value_asr_type);
        ASR::ttype_t* el_asr_type = key_or_value == 0 ? key_asr_type : value_asr_type;
        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value *cond = builder->CreateICmpSGT(
                                        capacity,
                                        llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), idx_ptr));
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* idx = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), idx_ptr);
            llvm::Value* key_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context), llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), key_mask, idx));
            llvm::Value* is_key_set = builder->CreateICmpEQ(key_mask_value,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)));

            llvm_utils->create_if_else(is_key_set, [&]() {
                llvm::Value* dict_i = llvm_utils->create_ptr_gep2(dict_type, key_value_pairs, idx);
                llvm::Value* kv_ll_i8 = builder->CreateBitCast(dict_i, llvm::Type::getInt8Ty(context)->getPointerTo());
                LLVM::CreateStore(*builder, kv_ll_i8, chain_itr);

                llvm::BasicBlock *loop2head = llvm::BasicBlock::Create(context, "loop2.head");
                llvm::BasicBlock *loop2body = llvm::BasicBlock::Create(context, "loop2.body");
                llvm::BasicBlock *loop2end = llvm::BasicBlock::Create(context, "loop2.end");

                // head
                llvm_utils->start_new_block(loop2head);
                {
                    llvm::Value *cond = builder->CreateICmpNE(
                        llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context), chain_itr),
                        llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo())
                    );
                    builder->CreateCondBr(cond, loop2body, loop2end);
                }

                // body
                llvm_utils->start_new_block(loop2body);
                {
                    llvm::Value* kv_struct_i8 = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context), chain_itr);
                    llvm::Value* kv_struct = builder->CreateBitCast(kv_struct_i8, kv_pair_type->getPointerTo());
                    llvm::Value* kv_el = llvm_utils->create_gep2(kv_pair_type, kv_struct, key_or_value);
                    if( !(LLVM::is_llvm_struct(el_asr_type) || ASRUtils::is_allocatable_descriptor_string(el_asr_type)) ) {
                        kv_el = llvm_utils->CreateLoad2(llvm_utils->get_type_from_ttype_t_util(nullptr, el_asr_type, module), kv_el);
                    }
                    llvm_utils->list_api->append(expr, elements_list, kv_el,
                                                 el_asr_type, module);
                    llvm::Value* next_kv_struct = llvm_utils->CreateLoad2(kv_pair_type, llvm_utils->create_gep2(kv_pair_type, kv_struct, 2));
                    LLVM::CreateStore(*builder, next_kv_struct, chain_itr);
                }

                builder->CreateBr(loop2head);

                // end
                llvm_utils->start_new_block(loop2end);
            }, [=]() {
            });
            llvm::Value* tmp = builder->CreateAdd(idx,
                        llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
            LLVM::CreateStore(*builder, tmp, idx_ptr);
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);
    }

    llvm::Value* LLVMList::read_item_using_ttype(ASR::ttype_t* el_asr_type, llvm::Value* list, llvm::Value* pos,
                                     bool enable_bounds_checking,
                                     llvm::Module* module, bool get_pointer) {
        // TODO: Fix when refactoring out type_codes
        std::string type_code = ASRUtils::get_type_code(el_asr_type);

        llvm::Type* list_type = get_list_type(nullptr, type_code, 0);
        llvm::Type* list_element_type = llvm_utils->get_type_from_ttype_t_util(nullptr, el_asr_type, module);

        if( enable_bounds_checking ) {
            check_index_within_bounds_using_type(list_type, list, pos, module);
        }

        llvm::Value* list_data = llvm_utils->CreateLoad2(list_element_type->getPointerTo(),
                                                         get_pointer_to_list_data_using_type(list_type, list));
        llvm::Value* element_ptr = llvm_utils->create_ptr_gep2(list_element_type, list_data, pos);
        if( get_pointer ) {
            return element_ptr;
        }
        return llvm_utils->CreateLoad2(list_element_type, element_ptr);
    }

    llvm::Value* LLVMList::len_using_type(llvm::Type* list_type, llvm::Value* list) {
        return llvm_utils->CreateLoad2(
                llvm::Type::getInt32Ty(context) ,get_pointer_to_current_end_point_using_type(
                    list_type, list));
    }

    llvm::Value* LLVMDict::len(llvm::Type* type, llvm::Value* dict) {
        return llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_occupancy(type, dict));
    }

    llvm::Value* LLVMDictSeparateChaining::len(llvm::Type* type, llvm::Value* dict) {
        return llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_occupancy(type, dict));
    }

    bool LLVMDictInterface::is_dict_present() {
        return is_dict_present_;
    }

    void LLVMDictInterface::set_is_dict_present(bool value) {
        is_dict_present_ = value;
    }

    LLVMDictInterface::~LLVMDictInterface() {
        typecode2dicttype.clear();
    }

    LLVMDict::~LLVMDict() {
    }

    LLVMDictSeparateChaining::~LLVMDictSeparateChaining() {
    }

    LLVMDictOptimizedLinearProbing::~LLVMDictOptimizedLinearProbing() {}

    void LLVMList::resize_if_needed_using_typecode(std::string& type_code, llvm::Value* list, llvm::Value* n,
                                    llvm::Value* capacity, int32_t type_size,
                                    llvm::Type* el_type, llvm::Module* module) {
        llvm::Type* list_type = get_list_type(el_type, type_code, type_size);
        llvm::Value *cond = builder->CreateICmpEQ(n, capacity);
        llvm::Function *fn = builder->GetInsertBlock()->getParent();
        llvm::BasicBlock *thenBB = llvm::BasicBlock::Create(context, "then", fn);
        llvm::BasicBlock *elseBB = llvm::BasicBlock::Create(context, "else");
        llvm::BasicBlock *mergeBB = llvm::BasicBlock::Create(context, "ifcont");
        builder->CreateCondBr(cond, thenBB, elseBB);
        builder->SetInsertPoint(thenBB);
        llvm::Value* const type_size_ = llvm::ConstantInt::get(context,llvm::APInt(32, type_size));
        llvm::Value* new_capacity = builder->CreateMul(llvm::ConstantInt::get(context,
                                                       llvm::APInt(32, 2)), capacity);
        new_capacity = builder->CreateAdd(new_capacity, llvm::ConstantInt::get(context,
                                                        llvm::APInt(32, 1)));
        llvm::Value* arg_size = builder->CreateMul(type_size_, new_capacity);
        llvm::Value* copy_data_ptr = get_pointer_to_list_data_using_type(list_type, list);
        llvm::Value* copy_data = llvm_utils->CreateLoad2(el_type->getPointerTo() ,copy_data_ptr);
        copy_data = LLVM::lfortran_realloc(context, *module, *builder,
                                           copy_data, arg_size);
        { // Initialize newly allocated memory
            llvm::Value* newly_allocated_capacity = builder->CreateSub(new_capacity, capacity);
            llvm::Value* newly_allocated_capacity_whole_size = builder->CreateMul(type_size_, newly_allocated_capacity);
            llvm::Value* old_capacity_whole_size = builder->CreateMul(type_size_, capacity);
            llvm::Type* const realloc_ret_type = llvm::Type::getInt8Ty(context);
            llvm::Value* unset_new_memory = builder->CreateGEP(realloc_ret_type, copy_data, old_capacity_whole_size);
            builder->CreateMemSet(unset_new_memory, llvm::ConstantInt::get(context, llvm::APInt(8, 0)), newly_allocated_capacity_whole_size, llvm::MaybeAlign());
        }
        copy_data = builder->CreateBitCast(copy_data, el_type->getPointerTo());
        builder->CreateStore(copy_data, copy_data_ptr);
        builder->CreateStore(new_capacity, get_pointer_to_current_capacity_using_type(list_type, list));
        builder->CreateBr(mergeBB);
        llvm_utils->start_new_block(elseBB);
        llvm_utils->start_new_block(mergeBB);
    }

    void LLVMList::shift_end_point_by_one_using_typecode(std::string& type_code, llvm::Value* list) {
        llvm::Type* list_type = get_list_type(nullptr, type_code, 0);
        llvm::Value* end_point_ptr = get_pointer_to_current_end_point_using_type(list_type, list);
        llvm::Value* end_point = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                                            end_point_ptr);
        end_point = builder->CreateAdd(end_point, llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
        builder->CreateStore(end_point, end_point_ptr);
    }

    void LLVMList::append(ASR::expr_t* list_expr, llvm::Value* list, llvm::Value* item,
                          ASR::ttype_t* asr_type, llvm::Module* module) {
        std::string type_code = ASRUtils::get_type_code(asr_type);
        int type_size = std::get<1>(typecode2listtype[type_code]);
        llvm::Type* el_type = std::get<2>(typecode2listtype[type_code]);
        llvm::Type* list_type = std::get<0>(typecode2listtype[type_code]);


        llvm::Value* current_end_point = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                                                 get_pointer_to_current_end_point_using_type(list_type, list));
        llvm::Value* current_capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                                                get_pointer_to_current_capacity_using_type(list_type, list));
        resize_if_needed_using_typecode(type_code, list, current_end_point, current_capacity,
                         type_size, el_type, module);
        write_item(list_expr, list, current_end_point, item, asr_type, false, module);
        shift_end_point_by_one_using_typecode(type_code, list);
    }

    void LLVMList::insert_item([[maybe_unused]] ASR::expr_t* list_expr, llvm::Value* list, llvm::Value* pos,
                               llvm::Value* item, ASR::ttype_t* asr_type,
                               llvm::Module* module) {
        std::string type_code = ASRUtils::get_type_code(asr_type);

        llvm::Type* list_type = std::get<0>(typecode2listtype[type_code]);
        int type_size = std::get<1>(typecode2listtype[type_code]);
        llvm::Type* el_type = std::get<2>(typecode2listtype[type_code]);

        llvm::Value* current_end_point = llvm_utils->CreateLoad2(
                               llvm::Type::getInt32Ty(context), get_pointer_to_current_end_point_using_type(list_type, list));
        llvm::Value* current_capacity = llvm_utils->CreateLoad2(
                               llvm::Type::getInt32Ty(context), get_pointer_to_current_capacity_using_type(list_type, list));
        resize_if_needed_using_typecode(type_code, list, current_end_point, current_capacity,
                         type_size, el_type, module);

        /* While loop equivalent in C++:
         *  end_point         // nth index of list
         *  pos               // ith index to insert the element
         *  pos_ptr = pos;
         *  tmp_ptr = list[pos];
         *  tmp = 0;
         *
         * while(end_point > pos_ptr) {
         *      tmp           = list[pos + 1];
         *      list[pos + 1] = tmp_ptr;
         *      tmp_ptr       = tmp;
         *      pos_ptr++;
         *  }
         *
         * list[pos] = item;
         */

        // TODO: Should be created outside the user loop and not here.
        // LLVMList should treat them as data members and create them
        // only if they are NULL
        llvm::AllocaInst *tmp_ptr = llvm_utils->CreateAlloca(el_type);
        LLVM::CreateStore(*builder, read_item_using_ttype(asr_type, list, pos, false, module, false), tmp_ptr);
        llvm::Value* tmp = nullptr;

        // TODO: Should be created outside the user loop and not here.
        // LLVMList should treat them as data members and create them
        // only if they are NULL
        llvm::AllocaInst *pos_ptr = llvm_utils->CreateAlloca(
                                    llvm::Type::getInt32Ty(context));
        LLVM::CreateStore(*builder, pos, pos_ptr);

        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value *cond = builder->CreateICmpSGT(
                                        current_end_point,
                                        llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr));
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* next_index = builder->CreateAdd(
                            llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr),
                            llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
            tmp = read_item_using_ttype(asr_type, list, next_index, false, module, false);
            write_item_using_ttype(asr_type, list, next_index, llvm_utils->CreateLoad2(el_type, tmp_ptr), false, module);
            LLVM::CreateStore(*builder, tmp, tmp_ptr);

            tmp = builder->CreateAdd(
                        llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr),
                        llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
            LLVM::CreateStore(*builder, tmp, pos_ptr);
        }
        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);

        write_item(nullptr, list, pos, item, asr_type, false, module);
        shift_end_point_by_one_using_typecode(type_code, list);
    }

    void LLVMList::reserve(llvm::Value* list, llvm::Value* n,
                           ASR::ttype_t* asr_type, llvm::Module* module) {
        /**
         * C++ equivalent
         *
         * if( n > current_capacity ) {
         *     list_data = realloc(list_data, sizeof(el_type) * n);
         * }
         *
         */
        std::string type_code = ASRUtils::get_type_code(asr_type);

        llvm::Type* list_type = std::get<0>(typecode2listtype[type_code]);
        int type_size = std::get<1>(typecode2listtype[type_code]);
        llvm::Type* el_type = std::get<2>(typecode2listtype[type_code]);

        llvm::Value* capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_current_capacity_using_type(list_type, list));
        llvm_utils->create_if_else(builder->CreateICmpSGT(n, capacity), [&]() {
            llvm::Value* arg_size = builder->CreateMul(llvm::ConstantInt::get(context,
                                                    llvm::APInt(32, type_size)), n);
            llvm::Value* copy_data_ptr = get_pointer_to_list_data_using_type(list_type, list);
            llvm::Value* copy_data = llvm_utils->CreateLoad2(el_type->getPointerTo(), copy_data_ptr);
            copy_data = LLVM::lfortran_realloc(context, *module, *builder,
                                            copy_data, arg_size);
            copy_data = builder->CreateBitCast(copy_data, el_type->getPointerTo());
            builder->CreateStore(copy_data, copy_data_ptr);
            builder->CreateStore(n, get_pointer_to_current_capacity_using_type(list_type, list));
        }, []() {});
    }

    void LLVMList::reverse(ASR::ttype_t* el_asr_type, llvm::Value* list, llvm::Module* module) {

        /* Equivalent in C++:
         *
         * int i = 0;
         * int j = end_point - 1;
         *
         * tmp;
         *
         * while(j > i) {
         *      tmp = list[i];
         *      list[i] = list[j];
         *      list[j] = tmp;
         *      i = i + 1;
         *      j = j - 1;
         *  }
         */

        std::string type_code = ASRUtils::get_type_code(el_asr_type);

        llvm::Type* list_type = std::get<0>(typecode2listtype[type_code]);
        llvm::Value* end_point = llvm_utils->CreateLoad2(
                               llvm::Type::getInt32Ty(context) ,get_pointer_to_current_end_point_using_type(list_type, list));

        llvm::Type* pos_type = llvm::Type::getInt32Ty(context);
        llvm::AllocaInst *i = llvm_utils->CreateAlloca(pos_type);
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(
                                    context, llvm::APInt(32, 0)), i);       // i = 0
        llvm::AllocaInst *j = llvm_utils->CreateAlloca(pos_type);
        llvm::Value* tmp = nullptr;
        tmp = builder->CreateSub(end_point, llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
        LLVM::CreateStore(*builder, tmp, j);        // j = end_point - 1

        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value *cond = builder->CreateICmpSGT(llvm_utils->CreateLoad2(pos_type, j), llvm_utils->CreateLoad2(pos_type, i));
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            tmp = read_item_using_ttype(el_asr_type, list, llvm_utils->CreateLoad2(pos_type, i),
                false, module, false);    // tmp = list[i]
            write_item_using_ttype(el_asr_type, list, llvm_utils->CreateLoad2(pos_type, i),
                        read_item_using_ttype(el_asr_type, list, llvm_utils->CreateLoad2(pos_type, j),
                        false, module, false),
                        false, module);    // list[i] = list[j]
            write_item_using_ttype(el_asr_type, list, llvm_utils->CreateLoad2(pos_type, j),
                        tmp, false, module);    // list[j] = tmp

            tmp = builder->CreateAdd(
                        llvm_utils->CreateLoad2(pos_type, i),
                        llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
            LLVM::CreateStore(*builder, tmp, i);
            tmp = builder->CreateSub(
                        llvm_utils->CreateLoad2(pos_type,j),
                        llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
            LLVM::CreateStore(*builder, tmp, j);
        }
        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);
    }

    llvm::Value* LLVMList::find_item_position(llvm::Value* list,
        llvm::Value* item, ASR::ttype_t* item_type, llvm::Module* module,
        llvm::Value* start, llvm::Value* end) {
        llvm::Type* pos_type = llvm::Type::getInt32Ty(context);
        std::string type_code = ASRUtils::get_type_code(item_type);
        llvm::Type* list_type = std::get<0>(typecode2listtype[type_code]);

        // TODO: Should be created outside the user loop and not here.
        // LLVMList should treat them as data members and create them
        // only if they are NULL
        llvm::AllocaInst *i = llvm_utils->CreateAlloca(pos_type);
        if(start) {
            LLVM::CreateStore(*builder, start, i);
        }
        else {
            LLVM::CreateStore(*builder, llvm::ConstantInt::get(
                                context, llvm::APInt(32, 0)), i);
        }
        llvm::Value* end_point = nullptr;
        if(end) {
            end_point = end;
        }
        else {
            end_point = llvm_utils->CreateLoad2(
                llvm::Type::getInt32Ty(context), get_pointer_to_current_end_point_using_type(list_type, list));
        }
        llvm::Value* tmp = nullptr;

        /* Equivalent in C++:
         * int i = start;
         * while(list[i] != item && end_point > i) {
         *     i++;
         * }
         *
         * if (i == end_point) {
         *    std::cout << "The list does not contain the element";
         * }
         */

        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value* left_arg = read_item_using_ttype(item_type, list, llvm_utils->CreateLoad2(pos_type, i),
                false, module, LLVM::is_llvm_struct(item_type));
            llvm::Value* is_item_not_equal = builder->CreateNot(
                                                llvm_utils->is_equal_by_value(
                                                    left_arg, item,
                                                    module, item_type)
                                            );
            llvm::Value *cond = builder->CreateAnd(is_item_not_equal,
                                                   builder->CreateICmpSGT(end_point,
                                                    llvm_utils->CreateLoad2(pos_type, i)));
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            tmp = builder->CreateAdd(
                        llvm_utils->CreateLoad2(pos_type, i),
                        llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
            LLVM::CreateStore(*builder, tmp, i);
        }
        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);

        llvm::Value* cond = builder->CreateICmpEQ(
                              llvm_utils->CreateLoad2(pos_type, i), end_point);
        llvm::Value* start_greater_than_end = builder->CreateICmpSGE(
                                                llvm_utils->CreateLoad2(pos_type, i), end_point);
        llvm::Value* condition = builder->CreateOr(cond, start_greater_than_end);
        llvm_utils->create_if_else(condition, [&]() {
            std::string message = "The list does not contain the element: ";
            llvm::Value *fmt_ptr = LCompilers::create_global_string_ptr(context, *module, *builder, "ValueError: %s%d\n");
            llvm::Value *fmt_ptr2 = LCompilers::create_global_string_ptr(context, *module, *builder, message);
            print_error(context, *module, *builder, {fmt_ptr, fmt_ptr2, item});
            int exit_code_int = 1;
            llvm::Value *exit_code = llvm::ConstantInt::get(context,
                    llvm::APInt(32, exit_code_int));
            exit(context, *module, *builder, exit_code);
        }, [=]() {
        });
        return llvm_utils->CreateLoad2(pos_type, i);
    }

    llvm::Value* LLVMList::index(llvm::Value* list, llvm::Value* item,
                                llvm::Value* start, llvm::Value* end,
                                ASR::ttype_t* item_type, llvm::Module* module) {
        return LLVMList::find_item_position(list, item, item_type, module, start, end);
    }

    llvm::Value* LLVMList::count(llvm::Value* list, llvm::Value* item,
                                ASR::ttype_t* item_type, llvm::Module* module) {
        std::string type_code = ASRUtils::get_type_code(item_type);
        llvm::Type* list_type = std::get<0>(typecode2listtype[type_code]);
        llvm::Type* pos_type = llvm::Type::getInt32Ty(context);
        llvm::Value* current_end_point = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_current_end_point_using_type(list_type, list));
        llvm::AllocaInst *i = llvm_utils->CreateAlloca(pos_type);
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(
                                    context, llvm::APInt(32, 0)), i);
        llvm::AllocaInst *cnt = llvm_utils->CreateAlloca(pos_type);
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(
                                    context, llvm::APInt(32, 0)), cnt);
        llvm::Value* tmp = nullptr;

        /* Equivalent in C++:
         * int i = 0;
         * int cnt = 0;
         * while(end_point > i) {
         *     if(list[i] == item) {
         *         tmp = cnt+1;
         *         cnt = tmp;
         *     }
         *     tmp = i+1;
         *     i = tmp;
         * }
         */

        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value *cond = builder->CreateICmpSGT(current_end_point,
                                         llvm_utils->CreateLoad2(pos_type, i));
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            // if occurrence found, increment cnt
            llvm::Value* left_arg = read_item_using_ttype(item_type, list, llvm_utils->CreateLoad2(pos_type, i),
                false, module, LLVM::is_llvm_struct(item_type));
            llvm::Value* cond = llvm_utils->is_equal_by_value(left_arg, item, module, item_type);
            llvm_utils->create_if_else(cond, [&]() {
                tmp = builder->CreateAdd(
                            llvm_utils->CreateLoad2(pos_type, cnt),
                            llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
                LLVM::CreateStore(*builder, tmp, cnt);
            }, [=]() {
            });
            // increment i
            tmp = builder->CreateAdd(
                        llvm_utils->CreateLoad2(pos_type, i),
                        llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
            LLVM::CreateStore(*builder, tmp, i);
        }
        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);

        return llvm_utils->CreateLoad2(pos_type, cnt);
    }

    void LLVMList::remove(llvm::Value* list, llvm::Value* item,
                          ASR::ttype_t* item_type, llvm::Module* module) {
        llvm::Type* pos_type = llvm::Type::getInt32Ty(context);
        std::string type_code = ASRUtils::get_type_code(item_type);
        llvm::Type* list_type = std::get<0>(typecode2listtype[type_code]);
        llvm::Value* current_end_point = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_current_end_point_using_type(list_type, list));
        // TODO: Should be created outside the user loop and not here.
        // LLVMList should treat them as data members and create them
        // only if they are NULL
        llvm::AllocaInst *item_pos = llvm_utils->CreateAlloca(pos_type);
        llvm::Value* tmp = LLVMList::find_item_position(list, item, item_type, module);
        LLVM::CreateStore(*builder, tmp, item_pos);

        // Free the heap-allocated char data of the removed string element
        // before the shift loop overwrites its descriptor.
        if (ASRUtils::is_allocatable_descriptor_string(item_type)) {
            llvm::Value* pos_val = llvm_utils->CreateLoad2(pos_type, item_pos);
            llvm::Value* el_ptr = read_item_using_ttype(item_type, list, pos_val,
                false, module, true);
            llvm::Value* char_data = llvm_utils->CreateLoad2(
                llvm_utils->character_type,
                llvm_utils->create_gep2(llvm_utils->string_descriptor, el_ptr, 0));
            llvm_utils->lfortran_free(char_data);
        }

        /* While loop equivalent in C++:
         * item_pos = find_item_position();
         * while(end_point > item_pos + 1) {
         *     tmp = item_pos + 1;
         *     list[item_pos] = list[tmp];
         *     item_pos = tmp;
         * }
         */

        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value* pos_val = llvm_utils->CreateLoad2(pos_type, item_pos);
            llvm::Value* next_pos = builder->CreateAdd(pos_val,
                llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
            llvm::Value *cond = builder->CreateICmpSGT(current_end_point, next_pos);
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            tmp = builder->CreateAdd(
                        llvm_utils->CreateLoad2(pos_type, item_pos),
                        llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
            write_item_using_ttype(item_type, list, llvm_utils->CreateLoad2(pos_type, item_pos),
                read_item_using_ttype(item_type, list, tmp, false, module, false), false, module);
            LLVM::CreateStore(*builder, tmp, item_pos);
        }
        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);

        // Decrement end point by one
        llvm::Value* end_point_ptr = get_pointer_to_current_end_point_using_type(list_type, list);
        llvm::Value* end_point = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context),end_point_ptr);
        end_point = builder->CreateSub(end_point, llvm::ConstantInt::get(
                                       context, llvm::APInt(32, 1)));
        builder->CreateStore(end_point, end_point_ptr);
    }

    llvm::Value* LLVMList::pop_last(llvm::Value* list, ASR::ttype_t* list_asr_type, llvm::Module* module) {
        // If list is empty, output error
        std::string el_type_code = ASRUtils::get_type_code(ASRUtils::get_contained_type(list_asr_type));
        llvm::Type* list_type = std::get<0>(typecode2listtype[el_type_code]);

        llvm::Value* end_point_ptr = get_pointer_to_current_end_point_using_type(list_type, list);
        llvm::Value* end_point = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context),end_point_ptr);

        llvm::Value* cond = builder->CreateICmpEQ(llvm::ConstantInt::get(
                                    context, llvm::APInt(32, 0)), end_point);
        llvm_utils->create_if_else(cond, [&]() {
            std::string message = "pop from empty list";
            llvm::Value *fmt_ptr = LCompilers::create_global_string_ptr(context, *module, *builder, "IndexError: %s\n");
            llvm::Value *fmt_ptr2 = LCompilers::create_global_string_ptr(context, *module, *builder, message);
            print_error(context, *module, *builder, {fmt_ptr, fmt_ptr2});
            int exit_code_int = 1;
            llvm::Value *exit_code = llvm::ConstantInt::get(context,
                    llvm::APInt(32, exit_code_int));
            exit(context, *module, *builder, exit_code);
        }, [=]() {
        });

        // Get last element of list
        llvm::Value* tmp = builder->CreateSub(end_point, llvm::ConstantInt::get(
                                    context, llvm::APInt(32, 1)));
        tmp = read_item_using_ttype(ASRUtils::get_contained_type(list_asr_type), list, tmp, false, module, LLVM::is_llvm_struct(list_asr_type));

        // Decrement end point by one
        end_point = builder->CreateSub(end_point, llvm::ConstantInt::get(
                                    context, llvm::APInt(32, 1)));
        builder->CreateStore(end_point, end_point_ptr);
        return tmp;
    }

    llvm::Value* LLVMList::pop_position(ASR::expr_t* list_expr, llvm::Value* list, llvm::Value* pos,
        ASR::ttype_t* list_element_type, llvm::Module* module) {
        /* Equivalent in C++:
         * while(end_point > pos + 1) {
         *     tmp = pos + 1;
         *     list[pos] = list[tmp];
         *     pos = tmp;
         * }
         */
        std::string el_type_code = ASRUtils::get_type_code(list_element_type);
        llvm::Type* list_type = std::get<0>(typecode2listtype[el_type_code]);

        llvm::Value* end_point_ptr = get_pointer_to_current_end_point_using_type(list_type, list);
        llvm::Value* end_point = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context),end_point_ptr);

        llvm::AllocaInst *pos_ptr = llvm_utils->CreateAlloca(
                                    llvm::Type::getInt32Ty(context));
        LLVM::CreateStore(*builder, pos, pos_ptr);

        // Get element to return
        llvm::Value* item = read_item_using_ttype(list_element_type, list, llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr),
                                      true, module, LLVM::is_llvm_struct(list_element_type));
        if( LLVM::is_llvm_struct(list_element_type) ) {
            LCOMPILERS_ASSERT(typecode2listtype.find(el_type_code) != typecode2listtype.end());
            llvm::AllocaInst *target = llvm_utils->CreateAlloca(
                std::get<2>(typecode2listtype[el_type_code]), nullptr,
                "pop_position_item");
            llvm_utils->deepcopy(list_expr, item, target, list_element_type, list_element_type, module);
            item = target;
        }

        llvm::Value* num_elements = builder->CreateSub(end_point, pos);
        llvm::Value* num_elements_shift = builder->CreateSub(num_elements,
        llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 1));

        llvm::Value* cond = builder->CreateICmpEQ(num_elements, llvm::ConstantInt::get(
                                                   context, llvm::APInt(32, 1)));

        llvm_utils->create_if_else(cond, [&](){}, [&](){
            llvm::Value *dest_ptr = read_item_using_ttype(list_element_type,
                                                             list, pos, true, module, true);
            llvm::Value *src_ptr = read_item_using_ttype(list_element_type, list,
                builder->CreateAdd(pos, llvm::ConstantInt::get(context, llvm::APInt(32, 1))),
                true, module, true);
            int32_t type_size = std::get<1>(typecode2listtype[el_type_code]);
            llvm::Value* llvm_type_size = llvm::ConstantInt::get(context, llvm::APInt(32, type_size));

        llvm::Value* bytes_to_move = builder->CreateMul(llvm_type_size, num_elements_shift);
            builder->CreateMemMove(dest_ptr, llvm::MaybeAlign(), src_ptr, llvm::MaybeAlign(), bytes_to_move);
        });

        // Decrement end point by one
        end_point = builder->CreateSub(end_point, llvm::ConstantInt::get(
                                       context, llvm::APInt(32, 1)));
        builder->CreateStore(end_point, end_point_ptr);

        return item;
    }

    void LLVMList::list_clear_using_type(llvm::Type* list_type, llvm::Value* list) {
        llvm::Value* end_point_ptr = get_pointer_to_current_end_point_using_type(list_type, list);
        llvm::Value* zero = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                                   llvm::APInt(32, 0));
        LLVM::CreateStore(*builder, zero, end_point_ptr);
    }

    void LLVMList::free_data_using_type(llvm::Type* list_type, llvm::Value* list, llvm::Module* /*module*/) {
        llvm::Type* el_type_ptr = list_type->getStructElementType(2);
        llvm::Value* data = llvm_utils->CreateLoad2(el_type_ptr, get_pointer_to_list_data_using_type(list_type, list));
        llvm_utils->lfortran_free(data);
    }


    void LLVMList::free_data_using_type(std::string& type_code, llvm::Value* list, llvm::Module* /*module*/) {
        llvm::Type* list_type = get_list_type(nullptr, type_code, 0);
        llvm::Type* list_el_type = std::get<2>(typecode2listtype[type_code]);
        llvm::Value* data = llvm_utils->CreateLoad2(list_el_type->getPointerTo(), get_pointer_to_list_data_using_type(list_type, list));
        llvm_utils->lfortran_free(data);
    }

    llvm::Value* LLVMList::check_list_equality(llvm::Value* l1, llvm::Value* l2,
                                                ASR::ttype_t* item_type,
                                                 llvm::LLVMContext& context,
                                                 llvm::IRBuilder<>* builder,
                                                 llvm::Module* module) {
        llvm::AllocaInst *is_equal = llvm_utils->CreateAlloca(llvm::Type::getInt1Ty(context));
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(context, llvm::APInt(1, 1)), is_equal);

        std::string type_code = ASRUtils::get_type_code(item_type);
        llvm::Type* list_type = get_list_type(nullptr, type_code, 0);
        llvm::Value *a_len = llvm_utils->list_api->len_using_type(list_type, l1);
        llvm::Value *b_len = llvm_utils->list_api->len_using_type(list_type, l2);
        llvm::Value *cond = builder->CreateICmpEQ(a_len, b_len);
        llvm::Function *fn = builder->GetInsertBlock()->getParent();
        llvm::BasicBlock *thenBB = llvm::BasicBlock::Create(context, "then", fn);
        llvm::BasicBlock *elseBB = llvm::BasicBlock::Create(context, "else");
        llvm::BasicBlock *mergeBB = llvm::BasicBlock::Create(context, "ifcont");
        builder->CreateCondBr(cond, thenBB, elseBB);
        builder->SetInsertPoint(thenBB);
        llvm::AllocaInst *idx = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(
                                    context, llvm::APInt(32, 0)), idx);
        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

            // head
           llvm_utils->start_new_block(loophead);
            {
                llvm::Value* i = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), idx);
                llvm::Value* cnd = builder->CreateICmpSLT(i, a_len);
                builder->CreateCondBr(cnd, loopbody, loopend);
            }

            // body
            llvm_utils->start_new_block(loopbody);
            {
                llvm::Value* i = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), idx);
                llvm::Value* left_arg = llvm_utils->list_api->read_item_using_ttype(item_type, l1, i,
                        false, module, LLVM::is_llvm_struct(item_type));
                llvm::Value* right_arg = llvm_utils->list_api->read_item_using_ttype(item_type, l2, i,
                        false, module, LLVM::is_llvm_struct(item_type));
                llvm::Value* res = llvm_utils->is_equal_by_value(left_arg, right_arg, module,
                                        item_type);
                res = builder->CreateAnd(
                    llvm_utils->CreateLoad2(llvm::Type::getInt1Ty(context), is_equal), res);
                LLVM::CreateStore(*builder, res, is_equal);
                i = builder->CreateAdd(i, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                        llvm::APInt(32, 1)));
                LLVM::CreateStore(*builder, i, idx);
            }

            builder->CreateBr(loophead);

            // end
            llvm_utils->start_new_block(loopend);

        builder->CreateBr(mergeBB);
        llvm_utils->start_new_block(elseBB);
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(context, llvm::APInt(1, 0)), is_equal);
        llvm_utils->start_new_block(mergeBB);
        return llvm_utils->CreateLoad2(llvm::Type::getInt1Ty(context), is_equal);
    }

    llvm::Value* LLVMList::check_list_inequality(llvm::Value* l1, llvm::Value* l2,
                                                 ASR::ttype_t* item_type,
                                                 llvm::LLVMContext& context,
                                                 llvm::IRBuilder<>* builder,
                                                 llvm::Module* module, int8_t overload_id) {
        /**
         * Equivalent in C++
         *
         * equality_holds = 1;
         * inequality_holds = 0;
         * i = 0;
         *
         * while( i < a_len && i < b_len && equality_holds ) {
         *     equality_holds &= (a[i] == b[i]);
         *     inequality_holds |= (a[i] op b[i]);
         *     i++;
         * }
         *
         * if( (i == a_len || i == b_len) && equality_holds ) {
         *     inequality_holds = a_len op b_len;
         * }
         *
         */

        std::string el_type_code = ASRUtils::get_type_code(item_type);
        llvm::Type* list_type = get_list_type(nullptr, el_type_code, 0);

        llvm::AllocaInst *equality_holds = llvm_utils->CreateAlloca(
                                                llvm::Type::getInt1Ty(context));
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(context, llvm::APInt(1, 1)),
                          equality_holds);
        llvm::AllocaInst *inequality_holds = llvm_utils->CreateAlloca(
                                                llvm::Type::getInt1Ty(context));
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(context, llvm::APInt(1, 0)),
                          inequality_holds);

        llvm::Value *a_len = llvm_utils->list_api->len_using_type(list_type, l1);
        llvm::Value *b_len = llvm_utils->list_api->len_using_type(list_type, l2);
        llvm::AllocaInst *idx = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(
                                    context, llvm::APInt(32, 0)), idx);
        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value* i = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context) , idx);
            llvm::Value* cnd = builder->CreateICmpSLT(i, a_len);
            cnd = builder->CreateAnd(cnd, builder->CreateICmpSLT(i, b_len));
            cnd = builder->CreateAnd(
                cnd, llvm_utils->CreateLoad2(llvm::Type::getInt1Ty(context), equality_holds));
            builder->CreateCondBr(cnd, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* i = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), idx);
            llvm::Value* left_arg = llvm_utils->list_api->read_item_using_ttype(item_type, l1, i,
                    false, module, LLVM::is_llvm_struct(item_type));
            llvm::Value* right_arg = llvm_utils->list_api->read_item_using_ttype(item_type, l2, i,
                    false, module, LLVM::is_llvm_struct(item_type));
            llvm::Value* res = llvm_utils->is_ineq_by_value(left_arg, right_arg, module,
                                    item_type, overload_id);
            res = builder->CreateOr(llvm_utils->CreateLoad2(llvm::Type::getInt1Ty(context), inequality_holds), res);
            LLVM::CreateStore(*builder, res, inequality_holds);
            res = llvm_utils->is_equal_by_value(left_arg, right_arg, module,
                                    item_type);
            res = builder->CreateAnd(llvm_utils->CreateLoad2(llvm::Type::getInt1Ty(context), equality_holds), res);
            LLVM::CreateStore(*builder, res, equality_holds);
            i = builder->CreateAdd(i, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                    llvm::APInt(32, 1)));
            LLVM::CreateStore(*builder, i, idx);
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);

        llvm::Value* cond = builder->CreateICmpEQ(
            llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), idx), a_len);
        cond = builder->CreateOr(cond, builder->CreateICmpEQ(
                                 llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), idx), b_len));
        cond = builder->CreateAnd(cond, llvm_utils->CreateLoad2(llvm::Type::getInt1Ty(context), equality_holds));
        llvm_utils->create_if_else(cond, [&]() {
            LLVM::CreateStore(*builder, llvm_utils->is_integer_ineq(a_len, b_len,
                overload_id), inequality_holds);
        }, []() {
            // LLVM::CreateStore(*builder, llvm::ConstantInt::get(
            //     context, llvm::APInt(1, 0)), inequality_holds);
        });

        return llvm_utils->CreateLoad2(llvm::Type::getInt1Ty(context), inequality_holds);
    }

    void LLVMList::list_repeat_copy(ASR::List_t* list_type, llvm::Value* repeat_list, llvm::Value* init_list,
                                    llvm::Value* num_times, llvm::Value* init_list_len,
                                    llvm::Module* module) {
        llvm::Type* pos_type = llvm::Type::getInt32Ty(context);
        std::string el_type_code = ASRUtils::get_type_code(list_type->m_type);
        llvm::AllocaInst *i = llvm_utils->CreateAlloca(pos_type);
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(
                                    context, llvm::APInt(32, 0)), i);       // i = 0
        llvm::AllocaInst *j = llvm_utils->CreateAlloca(pos_type);
        llvm::Value* tmp = nullptr;

        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value *cond = builder->CreateICmpSGT(num_times,
                                                       llvm_utils->CreateLoad2(pos_type, i));
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            LLVM::CreateStore(*builder, llvm::ConstantInt::get(
                                        context, llvm::APInt(32, 0)), j);       // j = 0

            llvm::BasicBlock *loop2head = llvm::BasicBlock::Create(context, "loop2.head");
            llvm::BasicBlock *loop2body = llvm::BasicBlock::Create(context, "loop2.body");
            llvm::BasicBlock *loop2end = llvm::BasicBlock::Create(context, "loop2.end");

            // head
            llvm_utils->start_new_block(loop2head);
            {
                llvm::Value *cond2 = builder->CreateICmpSGT(init_list_len,
                                                            llvm_utils->CreateLoad2(pos_type, j));
                builder->CreateCondBr(cond2, loop2body, loop2end);
            }

            // body
            llvm_utils->start_new_block(loop2body);
            {
                tmp = builder->CreateMul(init_list_len, llvm_utils->CreateLoad2(pos_type, i));
                tmp = builder->CreateAdd(tmp, llvm_utils->CreateLoad2(pos_type, j));
                write_item_using_ttype(list_type->m_type, repeat_list, tmp,
                           read_item_using_ttype(list_type->m_type, init_list, llvm_utils->CreateLoad2(pos_type, j),
                                     false, module, false),
                           false, module);
                tmp = builder->CreateAdd(
                            llvm_utils->CreateLoad2(pos_type, j),
                            llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
                LLVM::CreateStore(*builder, tmp, j);
            }
            builder->CreateBr(loop2head);

            // end
            llvm_utils->start_new_block(loop2end);

            tmp = builder->CreateAdd(
                        llvm_utils->CreateLoad2(pos_type, i),
                        llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
            LLVM::CreateStore(*builder, tmp, i);
        }
        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);
    }

    LLVMTuple::LLVMTuple(llvm::LLVMContext& context_,
                         LLVMUtils* llvm_utils_,
                         llvm::IRBuilder<>* builder_) :
    context(context_), llvm_utils(llvm_utils_), builder(builder_) {}

    llvm::Type* LLVMTuple::get_tuple_type(std::string& type_code,
                                          std::vector<llvm::Type*>& el_types) {
        if( typecode2tupletype.find(type_code) != typecode2tupletype.end() ) {
            return typecode2tupletype[type_code].first;
        }

        llvm::Type* llvm_tuple_type = llvm::StructType::create(context, el_types, "tuple");
        typecode2tupletype[type_code] = std::make_pair(llvm_tuple_type, el_types.size());
        return llvm_tuple_type;
    }

    llvm::Value* LLVMTuple::read_item(llvm::Value* llvm_tuple, ASR::Tuple_t* tuple_type,
                                      size_t pos, bool get_pointer) {
        llvm::Value* llvm_pos = llvm::ConstantInt::get(context, llvm::APInt(32, pos));
        llvm::Type* el_type = llvm_utils->get_type_from_ttype_t_util(nullptr, tuple_type->m_type[pos], llvm_utils->module);
        return read_item_using_pos_value(el_type, llvm_tuple, tuple_type, llvm_pos, get_pointer);
    }

    llvm::Value* LLVMTuple::read_item_using_pos_value(llvm::Type* el_type, llvm::Value* llvm_tuple, ASR::Tuple_t* tuple_type, llvm::Value* pos,
                                      bool get_pointer) {
        llvm::Type* llvm_tuple_type = llvm_utils->get_type_from_ttype_t_util(nullptr, (ASR::ttype_t*)tuple_type, llvm_utils->module);
        llvm::Value* item = llvm_utils->create_gep2(llvm_tuple_type, llvm_tuple, pos);
        if( get_pointer ) {
            return item;
        }
        return llvm_utils->CreateLoad2(el_type, item);
    }

    llvm::Value* LLVMTuple::read_item_using_pos(llvm::Type* el_type, llvm::Value* llvm_tuple, ASR::Tuple_t* tuple_type, size_t pos,
                                      bool get_pointer) {
        llvm::Value* llvm_pos = llvm::ConstantInt::get(context, llvm::APInt(32, pos));
        return read_item_using_pos_value(el_type, llvm_tuple, tuple_type, llvm_pos, get_pointer);
    }

    void LLVMTuple::tuple_init([[maybe_unused]] ASR::expr_t* tuple_expr, llvm::Value* llvm_tuple, std::vector<llvm::Value*>& values,
        ASR::Tuple_t* tuple_type, llvm::Module* module) {
        for( size_t i = 0; i < values.size(); i++ ) {
            llvm::Type* el_type = llvm_utils->get_type_from_ttype_t_util(nullptr, tuple_type->m_type[i], module);
            llvm::Value* item_ptr = read_item_using_pos(el_type, llvm_tuple, tuple_type, i, true);
            if (ASRUtils::is_descriptorString(tuple_type->m_type[i]) && ASRUtils::is_deferredLength_string(tuple_type->m_type[i])) {
                builder->CreateStore(llvm::Constant::getNullValue(llvm_utils->string_descriptor), item_ptr);
                ASR::String_t *t = ASR::down_cast<ASR::String_t>(ASRUtils::extract_type(tuple_type->m_type[i]));
                llvm_utils->set_string_memory_on_heap(t->m_physical_type, item_ptr, llvm_utils->get_string_length(t, item_ptr), t->m_kind);
            }

            llvm_utils->deepcopy(nullptr, values[i], item_ptr,
                                 tuple_type->m_type[i],
                                 tuple_type->m_type[i],
                                 module);
        }
    }

    void LLVMTuple::tuple_deepcopy([[maybe_unused]] ASR::expr_t* src_expr, llvm::Value* src, llvm::Value* dest,
        ASR::Tuple_t* tuple_type, llvm::Module* module) {
        LCOMPILERS_ASSERT(src->getType() == dest->getType());
        for( size_t i = 0; i < tuple_type->n_type; i++ ) {
            llvm::Type* el_type = llvm_utils->get_type_from_ttype_t_util(nullptr, tuple_type->m_type[i], module);
            llvm::Value* src_item = read_item_using_pos(el_type, src, tuple_type, i, 
                                            LLVM::is_llvm_struct(tuple_type->m_type[i]) ||
                                            ASRUtils::is_allocatable(tuple_type->m_type[i]));
            llvm::Value* dest_item_ptr = read_item_using_pos(el_type, dest, tuple_type, i, true);
            if (ASRUtils::is_descriptorString(tuple_type->m_type[i]) && ASRUtils::is_deferredLength_string(tuple_type->m_type[i])) {
                builder->CreateStore(llvm::Constant::getNullValue(llvm_utils->string_descriptor), dest_item_ptr);
                ASR::String_t *t = ASR::down_cast<ASR::String_t>(ASRUtils::extract_type(tuple_type->m_type[i]));
                llvm_utils->set_string_memory_on_heap(t->m_physical_type, dest_item_ptr, llvm_utils->get_string_length(t, dest_item_ptr), t->m_kind);
            }
            llvm_utils->deepcopy(nullptr, src_item, dest_item_ptr,
                                 tuple_type->m_type[i],
                                 tuple_type->m_type[i],
                                 module);
        }
    }

    llvm::Value* LLVMTuple::check_tuple_equality(llvm::Value* t1, llvm::Value* t2,
                                                 ASR::Tuple_t* tuple_type,
                                                 llvm::LLVMContext& context,
                                                 llvm::IRBuilder<>* builder,
                                                 llvm::Module* module) {
        llvm::Value* is_equal = llvm::ConstantInt::get(context, llvm::APInt(1, 1));
        for( size_t i = 0; i < tuple_type->n_type; i++ ) {
            llvm::Value* t1i = llvm_utils->tuple_api->read_item(t1, tuple_type, i, LLVM::is_llvm_struct(
                                              tuple_type->m_type[i]));
            llvm::Value* t2i = llvm_utils->tuple_api->read_item(t2, tuple_type, i, LLVM::is_llvm_struct(
                                              tuple_type->m_type[i]));
            llvm::Value* is_t1_eq_t2 = llvm_utils->is_equal_by_value(t1i, t2i, module,
                                        tuple_type->m_type[i]);
            is_equal = builder->CreateAnd(is_equal, is_t1_eq_t2);
        }
        return is_equal;
    }

    llvm::Value* LLVMTuple::check_tuple_inequality(llvm::Value* t1, llvm::Value* t2,
                                                 ASR::Tuple_t* tuple_type,
                                                 llvm::LLVMContext& context,
                                                 llvm::IRBuilder<>* builder,
                                                 llvm::Module* module, int8_t overload_id) {
        /**
         * Equivalent in C++
         *
         * equality_holds = 1;
         * inequality_holds = 0;
         * i = 0;
         *
         * // owing to compile-time access of indices,
         * // loop is unrolled into multiple if statements
         * while( i < a_len && equality_holds ) {
         *     inequality_holds |= (a[i] op b[i]);
         *     equality_holds &= (a[i] == b[i]);
         *     i++;
         * }
         *
         * return inequality_holds;
         *
         */

        llvm::AllocaInst *equality_holds = llvm_utils->CreateAlloca(
                                                llvm::Type::getInt1Ty(context));
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(context, llvm::APInt(1, 1)),
                          equality_holds);
        llvm::AllocaInst *inequality_holds = llvm_utils->CreateAlloca(
                                                llvm::Type::getInt1Ty(context));
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(context, llvm::APInt(1, 0)),
                          inequality_holds);

        for( size_t i = 0; i < tuple_type->n_type; i++ ) {
            llvm_utils->create_if_else(llvm_utils->CreateLoad2(llvm::Type::getInt1Ty(context), equality_holds), [&]() {
                llvm::Value* t1i = llvm_utils->tuple_api->read_item(t1, tuple_type, i, LLVM::is_llvm_struct(
                                                tuple_type->m_type[i]));
                llvm::Value* t2i = llvm_utils->tuple_api->read_item(t2, tuple_type, i, LLVM::is_llvm_struct(
                                                tuple_type->m_type[i]));
                llvm::Value* res = llvm_utils->is_ineq_by_value(t1i, t2i, module,
                                                tuple_type->m_type[i], overload_id);
                res = builder->CreateOr(llvm_utils->CreateLoad2(llvm::Type::getInt1Ty(context), inequality_holds), res);
                LLVM::CreateStore(*builder, res, inequality_holds);
                res = llvm_utils->is_equal_by_value(t1i, t2i, module, tuple_type->m_type[i]);
                res = builder->CreateAnd(llvm_utils->CreateLoad2(llvm::Type::getInt1Ty(context), equality_holds), res);
                LLVM::CreateStore(*builder, res, equality_holds);
            }, [](){});
        }

        return llvm_utils->CreateLoad2(llvm::Type::getInt1Ty(context), inequality_holds);
    }

    void LLVMTuple::concat(ASR::expr_t* tuple_1_expr, llvm::Value* t1, llvm::Value* t2, ASR::Tuple_t* tuple_type_1,
                           ASR::Tuple_t* tuple_type_2, llvm::Value* concat_tuple,
                           ASR::Tuple_t* concat_tuple_type, llvm::Module* module) {
        std::vector<llvm::Value*> values;
        for( size_t i = 0; i < tuple_type_1->n_type; i++ ) {
            values.push_back(llvm_utils->tuple_api->read_item(t1, tuple_type_1, i,
                LLVM::is_llvm_struct(tuple_type_1->m_type[i]) || ASRUtils::is_allocatable_descriptor_string(tuple_type_1->m_type[i])));
        }
        for( size_t i = 0; i < tuple_type_2->n_type; i++ ) {
            values.push_back(llvm_utils->tuple_api->read_item(t2, tuple_type_2, i,
                LLVM::is_llvm_struct(tuple_type_2->m_type[i]) || ASRUtils::is_allocatable_descriptor_string(tuple_type_2->m_type[i])));
        }
        tuple_init(tuple_1_expr, concat_tuple, values, concat_tuple_type,
                   module);
    }

    LLVMSetInterface::LLVMSetInterface(llvm::LLVMContext& context_,
        LLVMUtils* llvm_utils_,
        llvm::IRBuilder<>* builder_):
        context(context_),
        llvm_utils(std::move(llvm_utils_)),
        builder(std::move(builder_)),
        pos_ptr(nullptr), is_el_matching_var(nullptr),
        idx_ptr(nullptr), hash_iter(nullptr),
        hash_value(nullptr), polynomial_powers(nullptr),
        chain_itr(nullptr), chain_itr_prev(nullptr),
        old_capacity(nullptr), old_elems(nullptr),
        old_el_mask(nullptr), is_set_present_(false) {
    }

    bool LLVMSetInterface::is_set_present() {
        return is_set_present_;
    }

    void LLVMSetInterface::set_is_set_present(bool value) {
        is_set_present_ = value;
    }

    LLVMSetLinearProbing::LLVMSetLinearProbing(llvm::LLVMContext& context_,
        LLVMUtils* llvm_utils_,
        llvm::IRBuilder<>* builder_):
        LLVMSetInterface(context_, llvm_utils_, builder_) {
    }

    LLVMSetSeparateChaining::LLVMSetSeparateChaining(
        llvm::LLVMContext& context_,
        LLVMUtils* llvm_utils_,
        llvm::IRBuilder<>* builder_):
        LLVMSetInterface(context_, llvm_utils_, builder_) {
    }

    LLVMSetInterface::~LLVMSetInterface() {
        typecode2settype.clear();
    }

    LLVMSetLinearProbing::~LLVMSetLinearProbing() {
    }

    LLVMSetSeparateChaining::~LLVMSetSeparateChaining() {
    }

    llvm::Value* LLVMSetLinearProbing::get_pointer_to_occupancy(llvm::Type* type, llvm::Value* set) {
        return llvm_utils->create_gep2(type, set, 0);
    }

    llvm::Value* LLVMSetLinearProbing::get_pointer_to_capacity_using_type(llvm::Type* el_list_type, llvm::Value* set) {
        return llvm_utils->list_api->get_pointer_to_current_capacity_using_type(
            el_list_type, get_el_list(el_list_type, set));
    }

    llvm::Value* LLVMSetLinearProbing::get_el_list(llvm::Type* type, llvm::Value* set) {
        return llvm_utils->create_gep2(type, set, 1);
    }

    llvm::Value* LLVMSetLinearProbing::get_pointer_to_occupancy_using_type(llvm::Type* set_type, llvm::Value* set) {
        return llvm_utils->create_gep2(set_type, set, 0);
    }

    llvm::Value* LLVMSetLinearProbing::get_pointer_to_capacity_using_typecode(std::string& type_code, llvm::Value* set) {
        llvm::Type* set_type = get_set_type(type_code, 0, nullptr);
        return llvm_utils->list_api->get_pointer_to_current_capacity_using_type(
                            llvm_utils->list_api->get_list_type(nullptr, type_code, 0),
                            get_el_list(set_type, set));
    }

    llvm::Value* LLVMSetLinearProbing::get_pointer_to_mask(llvm::Type* type, llvm::Value* set) {
        return llvm_utils->create_gep2(type, set, 2);
    }

    llvm::Value* LLVMSetSeparateChaining::get_el_list(llvm::Type* /*set_type*/, llvm::Value* /*set*/) {
        return nullptr;
    }

    llvm::Value* LLVMSetSeparateChaining::get_pointer_to_occupancy(llvm::Type* type, llvm::Value* set) {
        return llvm_utils->create_gep2(type, set, 0);
    }

    llvm::Value* LLVMSetSeparateChaining::get_pointer_to_occupancy_using_type(llvm::Type* set_type,llvm::Value* set) {
        return llvm_utils->create_gep2(set_type, set, 0);
    }


    llvm::Value* LLVMSetSeparateChaining::get_pointer_to_capacity_using_typecode(std::string& type_code, llvm::Value* set) {
        llvm::Type* set_type = get_set_type(type_code, 0, nullptr);
        return llvm_utils->create_gep2(set_type, set, 2);
    }

    llvm::Value* LLVMSetSeparateChaining::get_pointer_to_number_of_filled_buckets(llvm::Type* type, llvm::Value* set) {
        return llvm_utils->create_gep2(type, set, 1);
    }

    llvm::Value* LLVMSetSeparateChaining::get_pointer_to_capacity_using_type(llvm::Type* el_list_type, llvm::Value* set) {
        return llvm_utils->create_gep2(el_list_type, set, 2);
    }

    llvm::Value* LLVMSetSeparateChaining::get_pointer_to_elems(llvm::Type* type, llvm::Value* set) {
        return llvm_utils->create_gep2(type, set, 3);
    }

    llvm::Value* LLVMSetSeparateChaining::get_pointer_to_mask(llvm::Type* type, llvm::Value* set) {
        return llvm_utils->create_gep2(type, set, 4);
    }

    llvm::Value* LLVMSetSeparateChaining::get_pointer_to_rehash_flag(llvm::Type* type, llvm::Value* set) {
        return llvm_utils->create_gep2(type, set, 5);
    }

    llvm::Type* LLVMSetLinearProbing::get_set_type(std::string type_code, int32_t type_size,
        llvm::Type* el_type) {
        is_set_present_ = true;
        if( typecode2settype.find(type_code) != typecode2settype.end() ) {
            return std::get<0>(typecode2settype[type_code]);
        }

        llvm::Type* el_list_type = llvm_utils->list_api->get_list_type(el_type,
                                        type_code, type_size);
        std::vector<llvm::Type*> set_type_vec = {llvm::Type::getInt32Ty(context),
                                                el_list_type,
                                                llvm::Type::getInt8Ty(context)->getPointerTo()};
        llvm::Type* set_desc = llvm::StructType::create(context, set_type_vec, "set");
        typecode2settype[type_code] = std::make_tuple(set_desc, type_size, el_type);
        return set_desc;
    }

    llvm::Type* LLVMSetSeparateChaining::get_set_type(
        std::string el_type_code, int32_t el_type_size, llvm::Type* el_type) {
        is_set_present_ = true;
        if( typecode2settype.find(el_type_code) != typecode2settype.end() ) {
            return std::get<0>(typecode2settype[el_type_code]);
        }

        std::vector<llvm::Type*> el_vec = {el_type, llvm::Type::getInt8Ty(context)->getPointerTo()};
        llvm::Type* elstruct = llvm::StructType::create(context, el_vec, "el");
        std::vector<llvm::Type*> set_type_vec = {llvm::Type::getInt32Ty(context),
                                                  llvm::Type::getInt32Ty(context),
                                                  llvm::Type::getInt32Ty(context),
                                                  elstruct->getPointerTo(),
                                                  llvm::Type::getInt8Ty(context)->getPointerTo(),
                                                  llvm::Type::getInt1Ty(context)};
        llvm::Type* set_desc = llvm::StructType::create(context, set_type_vec, "set");
        typecode2settype[el_type_code] = std::make_tuple(set_desc, el_type_size, el_type);
        typecode2elstruct[el_type_code] = elstruct;
        return set_desc;
    }

    void LLVMSetLinearProbing::set_init(std::string type_code, llvm::Value* set,
                           llvm::Module* module, size_t initial_capacity) {
        llvm::Type* el_type = std::get<2>(typecode2settype[type_code]);
        llvm::Type* set_type = get_set_type(type_code, 0, el_type);
        llvm::Value* n_ptr = get_pointer_to_occupancy(set_type, set);
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                                           llvm::APInt(32, 0)), n_ptr);
        llvm::Value* el_list = get_el_list(set_type, set);
        llvm_utils->list_api->list_init(type_code, el_list, module,
                                        checked_integer_cast<int32_t>(initial_capacity), checked_integer_cast<int32_t>(initial_capacity));
        llvm::DataLayout data_layout(module->getDataLayout());
        size_t mask_size = data_layout.getTypeAllocSize(llvm::Type::getInt8Ty(context));
        llvm::Value* llvm_capacity = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                            llvm::APInt(32, initial_capacity));
        llvm::Value* llvm_mask_size = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                            llvm::APInt(32, mask_size));
        llvm::Value* el_mask = LLVM::lfortran_calloc(context, *module, *builder, llvm_capacity,
                                                      llvm_mask_size);
        LLVM::CreateStore(*builder, el_mask, get_pointer_to_mask(set_type, set));
    }

    void LLVMSetSeparateChaining::set_init(
        std::string el_type_code, llvm::Value* set,
        llvm::Module* module, size_t initial_capacity) {
        llvm::Value* llvm_capacity = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                        llvm::APInt(32, initial_capacity));
        llvm::Type* el_type = typecode2elstruct[el_type_code];
        llvm::Type* set_type = get_set_type(el_type_code, 0, el_type);
        llvm::Value* rehash_flag_ptr = get_pointer_to_rehash_flag(set_type, set);
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(llvm::Type::getInt1Ty(context),
                            llvm::APInt(1, 1)), rehash_flag_ptr);
        set_init_given_initial_capacity(el_type_code, set, module, llvm_capacity);
    }

    void LLVMSetSeparateChaining::set_init_given_initial_capacity(
        std::string el_type_code, llvm::Value* set,
        llvm::Module* module, llvm::Value* llvm_capacity) {
        llvm::Type* el_type = typecode2elstruct[el_type_code];
        llvm::Type* set_type = get_set_type(el_type_code, 0, el_type);
        llvm::Value* rehash_flag_ptr = get_pointer_to_rehash_flag(set_type, set);
        llvm::Value* rehash_flag = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), rehash_flag_ptr);
        llvm::Value* llvm_zero = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), llvm::APInt(32, 0));
        llvm::Value* occupancy_ptr = get_pointer_to_occupancy(set_type, set);
        LLVM::CreateStore(*builder, llvm_zero, occupancy_ptr);
        llvm::Value* num_buckets_filled_ptr = get_pointer_to_number_of_filled_buckets(set_type, set);
        LLVM::CreateStore(*builder, llvm_zero, num_buckets_filled_ptr);

        llvm::DataLayout data_layout(module->getDataLayout());
        llvm::Type* el_list_type = llvm_utils->list_api->get_list_type(nullptr, el_type_code, 0);
        size_t el_type_size = data_layout.getTypeAllocSize(el_type);
        llvm::Value* llvm_el_size = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), llvm::APInt(32, el_type_size));
        llvm::Value* malloc_size = builder->CreateMul(llvm_capacity, llvm_el_size);
        llvm::Value* el_ptr = LLVM::lfortran_malloc(context, *module, *builder, malloc_size);
        rehash_flag = builder->CreateAnd(rehash_flag,
                        builder->CreateICmpNE(el_ptr,
                        llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()))
                    );
        el_ptr = builder->CreateBitCast(el_ptr, el_type->getPointerTo());
        LLVM::CreateStore(*builder, el_ptr, get_pointer_to_elems(set_type, set));

        size_t mask_size = data_layout.getTypeAllocSize(llvm::Type::getInt8Ty(context));
        llvm::Value* llvm_mask_size = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                            llvm::APInt(32, mask_size));
        llvm::Value* el_mask = LLVM::lfortran_calloc(context, *module, *builder, llvm_capacity,
                                                      llvm_mask_size);
        rehash_flag = builder->CreateAnd(rehash_flag,
                        builder->CreateICmpNE(el_mask,
                        llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()))
                    );
        LLVM::CreateStore(*builder, el_mask, get_pointer_to_mask(set_type, set));

        llvm::Value* capacity_ptr = get_pointer_to_capacity_using_type(el_list_type, set);
        LLVM::CreateStore(*builder, llvm_capacity, capacity_ptr);
        LLVM::CreateStore(*builder, rehash_flag, rehash_flag_ptr);
    }

    llvm::Value* LLVMSetInterface::get_el_hash(
        llvm::Value* capacity, llvm::Value* el,
        ASR::ttype_t* el_asr_type, llvm::Module* module) {
        // Write specialised hash functions for intrinsic types
        // This is to avoid unnecessary calls to C-runtime and do
        // as much as possible in LLVM directly.
        switch( el_asr_type->type ) {
            case ASR::ttypeType::Integer: {
                // Simple modulo with the capacity of the set.
                // We can update it later to do a better hash function
                // which produces lesser collisions.

                llvm::Value* int_hash = builder->CreateZExtOrTrunc(
                    builder->CreateURem(el,
                    builder->CreateZExtOrTrunc(capacity, el->getType())),
                    capacity->getType()
                );
                return int_hash;
            }
            case ASR::ttypeType::String: {
                // Polynomial rolling hash function for strings
                llvm::Value* null_char = llvm::ConstantInt::get(llvm::Type::getInt8Ty(context),
                                                                llvm::APInt(8, '\0'));
                llvm::Value* p = llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 31));
                llvm::Value* m = llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 100000009));
                hash_value = llvm_utils->CreateAlloca(llvm::Type::getInt64Ty(context), nullptr, "hash_value");
                hash_iter = llvm_utils->CreateAlloca(llvm::Type::getInt64Ty(context), nullptr, "hash_iter");
                polynomial_powers = llvm_utils->CreateAlloca(llvm::Type::getInt64Ty(context), nullptr, "p_pow");
                LLVM::CreateStore(*builder,
                    llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 0)),
                    hash_value);
                LLVM::CreateStore(*builder,
                    llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 1)),
                    polynomial_powers);
                LLVM::CreateStore(*builder,
                    llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 0)),
                    hash_iter);
                llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
                llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
                llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

                // head
                llvm_utils->start_new_block(loophead);
                {
                    llvm::Value* i = llvm_utils->CreateLoad2(llvm::Type::getInt64Ty(context), hash_iter);
                    llvm::Value* c = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context), llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), el, i));
                    llvm::Value *cond = builder->CreateICmpNE(c, null_char);
                    builder->CreateCondBr(cond, loopbody, loopend);
                }

                // body
                llvm_utils->start_new_block(loopbody);
                {
                    // for c in el:
                    //     hash_value = (hash_value + (ord(c) + 1) * p_pow) % m
                    //     p_pow = (p_pow * p) % m
                    llvm::Value* i = llvm_utils->CreateLoad2(llvm::Type::getInt64Ty(context), hash_iter);
                    llvm::Value* c = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context), llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), el, i));
                    llvm::Value* p_pow = llvm_utils->CreateLoad2(llvm::Type::getInt64Ty(context), polynomial_powers);
                    llvm::Value* hash = llvm_utils->CreateLoad2(llvm::Type::getInt64Ty(context), hash_value);
                    c = builder->CreateZExt(c, llvm::Type::getInt64Ty(context));
                    c = builder->CreateAdd(c, llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 1)));
                    c = builder->CreateMul(c, p_pow);
                    c = builder->CreateSRem(c, m);
                    hash = builder->CreateAdd(hash, c);
                    hash = builder->CreateSRem(hash, m);
                    LLVM::CreateStore(*builder, hash, hash_value);
                    p_pow = builder->CreateMul(p_pow, p);
                    p_pow = builder->CreateSRem(p_pow, m);
                    LLVM::CreateStore(*builder, p_pow, polynomial_powers);
                    i = builder->CreateAdd(i, llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 1)));
                    LLVM::CreateStore(*builder, i, hash_iter);
                }

                builder->CreateBr(loophead);

                // end
                llvm_utils->start_new_block(loopend);
                llvm::Value* hash = llvm_utils->CreateLoad2(llvm::Type::getInt64Ty(context), hash_value);
                hash = builder->CreateTrunc(hash, llvm::Type::getInt32Ty(context));
                return builder->CreateSRem(hash, capacity);
            }
            case ASR::ttypeType::Tuple: {
                llvm::Value* tuple_hash = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), llvm::APInt(32, 0));
                ASR::Tuple_t* asr_tuple = ASR::down_cast<ASR::Tuple_t>(el_asr_type);
                for( size_t i = 0; i < asr_tuple->n_type; i++ ) {
                    llvm::Value* llvm_tuple_i = llvm_utils->tuple_api->read_item(el, asr_tuple, i,
                                                    LLVM::is_llvm_struct(asr_tuple->m_type[i]));
                    tuple_hash = builder->CreateAdd(tuple_hash, get_el_hash(capacity, llvm_tuple_i,
                                                                             asr_tuple->m_type[i], module));
                    tuple_hash = builder->CreateSRem(tuple_hash, capacity);
                }
                return tuple_hash;
            }
            case ASR::ttypeType::Logical: {
                return builder->CreateZExt(el, llvm::Type::getInt32Ty(context));
            }
            default: {
                throw LCompilersException("Hashing " + ASRUtils::type_to_str_python_expr(el_asr_type, nullptr) +
                                          " isn't implemented yet.");
            }
        }
    }

    void LLVMSetLinearProbing::resolve_collision(
        llvm::Value* capacity, llvm::Value* el_hash,
        llvm::Value* el, llvm::Value* el_list,
        llvm::Value* el_mask, llvm::Module* module,
        ASR::ttype_t* el_asr_type, bool for_read) {

        /**
         * C++ equivalent:
         *
         * pos = el_hash;
         *
         * while( true ) {
         *     is_el_skip = el_mask_value == 3;     // tombstone
         *     is_el_set = el_mask_value != 0;
         *     is_el_matching = 0;
         *
         *     compare_elems = is_el_set && !is_el_skip;
         *     if( compare_elems ) {
         *         original_el = el_list[pos];
         *         is_el_matching = el == original_el;
         *     }
         *
         *     cond;
         *     if( for_read ) {
         *         // for reading, continue to next pos
         *         // even if current pos is tombstone
         *         cond = (is_el_set && !is_el_matching) || is_el_skip;
         *     }
         *     else {
         *         // for writing, do not continue
         *         // if current pos is tombstone
         *         cond = is_el_set && !is_el_matching && !is_el_skip;
         *     }
         *
         *     if( cond ) {
         *         pos += 1;
         *         pos %= capacity;
         *     }
         *     else {
         *         break;
         *     }
         * }
         *
         */

        if( !for_read ) {
            pos_ptr = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        }
        is_el_matching_var = llvm_utils->CreateAlloca(llvm::Type::getInt1Ty(context));
        std::string el_type_code = ASRUtils::get_type_code(el_asr_type);

        LLVM::CreateStore(*builder, el_hash, pos_ptr);

        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value* pos = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr);
            llvm::Value* el_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context),
                llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), el_mask, pos));
            llvm::Value* is_el_skip = builder->CreateICmpEQ(el_mask_value,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 3)));
            llvm::Value* is_el_set = builder->CreateICmpNE(el_mask_value,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 0)));
            llvm::Value* is_el_matching = llvm::ConstantInt::get(llvm::Type::getInt1Ty(context),
                                                                llvm::APInt(1, 0));
            LLVM::CreateStore(*builder, is_el_matching, is_el_matching_var);
            llvm::Value* compare_elems = builder->CreateAnd(is_el_set,
                                            builder->CreateNot(is_el_skip));
            llvm_utils->create_if_else(compare_elems, [&]() {
                llvm::Value* original_el = llvm_utils->list_api->read_item_using_ttype(el_asr_type, el_list, pos,
                                false, module, LLVM::is_llvm_struct(el_asr_type));
                is_el_matching = llvm_utils->is_equal_by_value(el, original_el, module,
                                                                el_asr_type);
                LLVM::CreateStore(*builder, is_el_matching, is_el_matching_var);
            }, [=]() {
            });
            // TODO: Allow safe exit if pos becomes el_hash again.
            // Ideally should not happen as set will be resized once
            // load factor touches a threshold (which will always be less than 1)
            // so there will be some el which will not be set. However for safety
            // we can add an exit from the loop with a error message.
            llvm::Value *cond = nullptr;
            if( for_read ) {
                cond = builder->CreateAnd(is_el_set, builder->CreateNot(
                            llvm_utils->CreateLoad2(llvm::Type::getInt1Ty(context), is_el_matching_var)));
                cond = builder->CreateOr(is_el_skip, cond);
            } else {
                cond = builder->CreateAnd(is_el_set, builder->CreateNot(is_el_skip));
                cond = builder->CreateAnd(cond, builder->CreateNot(
                            llvm_utils->CreateLoad2(llvm::Type::getInt1Ty(context), is_el_matching_var)));
            }
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* pos = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr);
            pos = builder->CreateAdd(pos, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                                                llvm::APInt(32, 1)));
            pos = builder->CreateSRem(pos, capacity);
            LLVM::CreateStore(*builder, pos, pos_ptr);
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);
    }

    void LLVMSetSeparateChaining::resolve_collision(
        llvm::Value* el_hash, llvm::Value* el, llvm::Value* el_linked_list,
        llvm::Type* el_struct_type, llvm::Value* el_mask,
        llvm::Module* module, ASR::ttype_t* el_asr_type) {
        /**
         * C++ equivalent:
         *
         * ll_exists = el_mask_value == 1;
         * if( ll_exists ) {
         *     chain_itr = ll_head;
         * }
         * else {
         *     chain_itr = nullptr;
         * }
         * is_el_matching = 0;
         *
         * while( chain_itr != nullptr && !is_el_matching ) {
         *     chain_itr_prev = chain_itr;
         *     is_el_matching = (el == el_struct_el);
         *     if( !is_el_matching ) {
         *         chain_itr = next_el_struct;  // (*chain_itr)[1]
         *     }
         * }
         *
         * // now, chain_itr either points to element or is nullptr
         *
         */

        chain_itr = llvm_utils->CreateAlloca(llvm::Type::getInt8Ty(context)->getPointerTo());
        chain_itr_prev = llvm_utils->CreateAlloca(llvm::Type::getInt8Ty(context)->getPointerTo());
        is_el_matching_var = llvm_utils->CreateAlloca(llvm::Type::getInt1Ty(context));

        LLVM::CreateStore(*builder,
                llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()), chain_itr_prev);
        llvm::Value* el_mask_value = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context), llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), el_mask, el_hash));
        llvm_utils->create_if_else(builder->CreateICmpEQ(el_mask_value,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1))), [&]() {
            llvm::Value* el_ll_i8 = builder->CreateBitCast(el_linked_list, llvm::Type::getInt8Ty(context)->getPointerTo());
            LLVM::CreateStore(*builder, el_ll_i8, chain_itr);
        }, [&]() {
            LLVM::CreateStore(*builder,
                    llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()), chain_itr);
        });
        LLVM::CreateStore(*builder,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(1, 0)),
            is_el_matching_var
        );
        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value *cond = builder->CreateICmpNE(
                llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), chain_itr),
                llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo())
            );
            cond = builder->CreateAnd(cond, builder->CreateNot(
                    llvm_utils->CreateLoad2(llvm::Type::getInt1Ty(context), is_el_matching_var)));
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* el_struct_i8
                = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), chain_itr);
            LLVM::CreateStore(*builder, el_struct_i8, chain_itr_prev);
            llvm::Value* el_struct = builder->CreateBitCast(el_struct_i8, el_struct_type->getPointerTo());
            llvm::Value* el_struct_el = llvm_utils->create_gep2(el_struct_type, el_struct, 0);
            if( !LLVM::is_llvm_struct(el_asr_type) ) {
                el_struct_el = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context), el_struct_el);
            }
            LLVM::CreateStore(*builder, llvm_utils->is_equal_by_value(el, el_struct_el,
                                module, el_asr_type), is_el_matching_var);
            llvm_utils->create_if_else(builder->CreateNot(llvm_utils->CreateLoad2(llvm::Type::getInt1Ty(context), is_el_matching_var)), [&]() {
                llvm::Value* next_el_struct = llvm_utils->CreateLoad2(el_struct_type, llvm_utils->create_gep2(el_struct_type, el_struct, 1));
                LLVM::CreateStore(*builder, next_el_struct, chain_itr);
            }, []() {});
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);

    }

    void LLVMSetLinearProbing::resolve_collision_for_write(
        ASR::expr_t* set_expr, llvm::Value* set, llvm::Value* el_hash, llvm::Value* el,
        llvm::Module* module, ASR::ttype_t* el_asr_type) {

        /**
         * C++ equivalent:
         *
         * resolve_collision();     // modifies pos
         * el_list[pos] = el;
         * el_mask_value = el_mask[pos];
         * is_slot_empty = el_mask_value == 0 || el_mask_value == 3;
         * occupancy += is_slot_empty;
         * linear_prob_happened = (el_hash != pos) || (el_mask[el_hash] == 2);
         * set_max_2 = linear_prob_happened ? 2 : 1;
         * el_mask[el_hash] = set_max_2;
         * el_mask[pos] = set_max_2;
         *
         */
        std::string type_code = ASRUtils::get_type_code(el_asr_type);
        llvm::Type* set_type = get_set_type(type_code, 0, nullptr);
        llvm::Value* el_list = get_el_list(set_type, set);
        std::string el_type_code = ASRUtils::get_type_code(el_asr_type);
        llvm::Value* el_mask = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(),
                                                       get_pointer_to_mask(set_type, set));
        llvm::Value* capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                                        get_pointer_to_capacity_using_typecode(el_type_code, set));
        this->resolve_collision(capacity, el_hash, el, el_list, el_mask, module, el_asr_type);
        llvm::Value* pos = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr);
        llvm_utils->list_api->write_item(set_expr, el_list, pos, el,
                                         el_asr_type, false, module);

        llvm::Value* el_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context),
                llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), el_mask, pos));
        llvm::Value* is_slot_empty = builder->CreateICmpEQ(el_mask_value,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 0)));
        is_slot_empty = builder->CreateOr(is_slot_empty, builder->CreateICmpEQ(el_mask_value,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 3))));
        llvm::Value* occupancy_ptr = get_pointer_to_occupancy(set_type, set);
        is_slot_empty = builder->CreateZExt(is_slot_empty, llvm::Type::getInt32Ty(context));
        llvm::Value* occupancy = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), occupancy_ptr);
        LLVM::CreateStore(*builder, builder->CreateAdd(occupancy, is_slot_empty),
                          occupancy_ptr);

        llvm::Value* linear_prob_happened = builder->CreateICmpNE(el_hash, pos);
        linear_prob_happened = builder->CreateOr(linear_prob_happened,
            builder->CreateICmpEQ(
                llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context),
                                        llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), el_mask, el_hash)),
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 2)
            ))
        );
        llvm::Value* set_max_2 = builder->CreateSelect(linear_prob_happened,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 2)),
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)));
        LLVM::CreateStore(*builder, set_max_2, llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context),
                                                            el_mask, el_hash));
        LLVM::CreateStore(*builder, set_max_2, llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context),
                                                            el_mask, pos));
    }

    void LLVMSetSeparateChaining::resolve_collision_for_write(
        ASR::expr_t* set_expr, llvm::Value* set, llvm::Value* el_hash, llvm::Value* el,
        llvm::Module* module, ASR::ttype_t* el_asr_type) {
        /**
         * C++ equivalent:
         *
         * el_linked_list = elems[el_hash];
         * resolve_collision(el);   // modifies chain_itr
         * do_insert = chain_itr == nullptr;
         *
         * if( do_insert ) {
         *     if( chain_itr_prev != nullptr ) {
         *         new_el_struct = malloc(el_struct_size);
         *         new_el_struct[0] = el;
         *         new_el_struct[1] = nullptr;
         *         chain_itr_prev[1] = new_el_struct;
         *     }
         *     else {
         *         el_linked_list[0] = el;
         *         el_linked_list[1] = nullptr;
         *     }
         *     occupancy += 1;
         * }
         * else {
         *     el_struct[0] = el;
         * }
         *
         * buckets_filled_delta = el_mask[el_hash] == 0;
         * buckets_filled += buckets_filled_delta;
         * el_mask[el_hash] = 1;
         *
         */

        llvm::Type* el_struct_type = typecode2elstruct[ASRUtils::get_type_code(el_asr_type)];
        llvm::Type* set_Type = get_set_type(ASRUtils::get_type_code(el_asr_type), 0, el_struct_type);
        llvm::Value* elems = llvm_utils->CreateLoad2(el_struct_type->getPointerTo(), get_pointer_to_elems(set_Type, set));
        llvm::Value* el_linked_list = llvm_utils->create_ptr_gep2(el_struct_type, elems, el_hash);
        llvm::Value* el_mask = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_mask(set_Type, set));
        this->resolve_collision(el_hash, el, el_linked_list, el_struct_type,
                                el_mask, module, el_asr_type);
        llvm::Value* el_struct_i8 = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context), chain_itr);

        llvm::Function *fn = builder->GetInsertBlock()->getParent();
        llvm::BasicBlock *thenBB = llvm::BasicBlock::Create(context, "then", fn);
        llvm::BasicBlock *elseBB = llvm::BasicBlock::Create(context, "else");
        llvm::BasicBlock *mergeBB = llvm::BasicBlock::Create(context, "ifcont");
        llvm::Value* do_insert = builder->CreateICmpEQ(el_struct_i8,
            llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()));
        builder->CreateCondBr(do_insert, thenBB, elseBB);
        llvm::Type* set_type = get_set_type(ASRUtils::get_type_code(el_asr_type), 0, nullptr);

        builder->SetInsertPoint(thenBB);
        {
            llvm_utils->create_if_else(builder->CreateICmpNE(
                    llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), chain_itr_prev),
                    llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo())), [&]() {
                llvm::DataLayout data_layout(module->getDataLayout());
                size_t el_struct_size = data_layout.getTypeAllocSize(el_struct_type);
                llvm::Value* malloc_size = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), el_struct_size);
                llvm::Value* new_el_struct_i8 = LLVM::lfortran_malloc(context, *module, *builder, malloc_size);
                llvm::Value* new_el_struct = builder->CreateBitCast(new_el_struct_i8, el_struct_type->getPointerTo());
                llvm_utils->deepcopy(set_expr, el, llvm_utils->create_gep2(el_struct_type, new_el_struct, 0), el_asr_type, el_asr_type, module);
                LLVM::CreateStore(*builder,
                    llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()),
                    llvm_utils->create_gep2(el_struct_type, new_el_struct, 1));
                llvm::Value* el_struct_prev_i8 = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), chain_itr_prev);
                llvm::Value* el_struct_prev = builder->CreateBitCast(el_struct_prev_i8, el_struct_type->getPointerTo());
                LLVM::CreateStore(*builder, new_el_struct_i8, llvm_utils->create_gep2(el_struct_type, el_struct_prev, 1));
            }, [&]() {
                llvm_utils->deepcopy(set_expr, el, llvm_utils->create_gep2(el_struct_type, el_linked_list, 0), el_asr_type, el_asr_type, module);
                LLVM::CreateStore(*builder,
                    llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()),
                    llvm_utils->create_gep2(el_struct_type, el_linked_list, 1));
            });
            llvm::Value* occupancy_ptr = get_pointer_to_occupancy(set_type, set);
            llvm::Value* occupancy = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), occupancy_ptr);
            occupancy = builder->CreateAdd(occupancy,
                llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 1));
            LLVM::CreateStore(*builder, occupancy, occupancy_ptr);
        }
        builder->CreateBr(mergeBB);
        llvm_utils->start_new_block(elseBB);
        {
            llvm::Value* el_struct = builder->CreateBitCast(el_struct_i8, el_struct_type->getPointerTo());
            llvm_utils->deepcopy(set_expr, el, llvm_utils->create_gep2(el_struct_type, el_struct, 0), el_asr_type, el_asr_type, module);
        }
        llvm_utils->start_new_block(mergeBB);
        llvm::Value* buckets_filled_ptr = get_pointer_to_number_of_filled_buckets(set_type, set);
        llvm::Value* el_mask_value_ptr = llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), el_mask, el_hash);
        llvm::Value* el_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context),el_mask_value_ptr);
        llvm::Value* buckets_filled_delta = builder->CreateICmpEQ(el_mask_value,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 0)));
        llvm::Value* buckets_filled = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), buckets_filled_ptr);
        buckets_filled = builder->CreateAdd(
            buckets_filled,
            builder->CreateZExt(buckets_filled_delta, llvm::Type::getInt32Ty(context))
        );
        LLVM::CreateStore(*builder, buckets_filled, buckets_filled_ptr);
        LLVM::CreateStore(*builder,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)),
            el_mask_value_ptr);
    }

    void LLVMSetLinearProbing::rehash(
        ASR::expr_t* set_expr, llvm::Value* set, llvm::Module* module, ASR::ttype_t* el_asr_type) {

        /**
         * C++ equivalent:
         *
         * old_capacity = capacity;
         * capacity = 2 * capacity + 1;
         *
         * idx = 0;
         * while( old_capacity > idx ) {
         *     is_el_set = el_mask[idx] != 0;
         *     if( is_el_set ) {
         *         el = el_list[idx];
         *         el_hash = get_el_hash(); // with new capacity
         *         resolve_collision();     // with new_el_list; modifies pos
         *         new_el_list[pos] = el;
         *         linear_prob_happened = el_hash != pos;
         *         set_max_2 = linear_prob_happened ? 2 : 1;
         *         new_el_mask[el_hash] = set_max_2;
         *         new_el_mask[pos] = set_max_2;
         *     }
         *     idx += 1;
         * }
         *
         * free(el_list);
         * free(el_mask);
         * el_list = new_el_list;
         * el_mask = new_el_mask;
         *
         */

        std::string el_type_code = ASRUtils::get_type_code(el_asr_type);
        llvm::Type* el_llvm_type = std::get<2>(typecode2settype[el_type_code]);
        int32_t el_type_size = std::get<1>(typecode2settype[el_type_code]);
        /*llvm::Type* set_type = std::get<0>(typecode2settype[el_type_code]);*/

        llvm::Value* capacity_ptr = get_pointer_to_capacity_using_typecode(el_type_code, set);
        llvm::Value* old_capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), capacity_ptr);
        llvm::Value* capacity = builder->CreateMul(old_capacity, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                                                       llvm::APInt(32, 2)));
        capacity = builder->CreateAdd(capacity, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                                                       llvm::APInt(32, 1)));
        LLVM::CreateStore(*builder, capacity, capacity_ptr);

        llvm::Type* set_type = get_set_type(el_type_code, 0, el_llvm_type);
        llvm::Value* el_list = get_el_list(set_type, set);
        llvm::Value* new_el_list = llvm_utils->CreateAlloca(llvm_utils->list_api->get_list_type(el_llvm_type,
                                                          el_type_code, el_type_size));
        llvm_utils->list_api->list_init(el_type_code, new_el_list, module, capacity, capacity);

        llvm::Value* el_mask = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_mask(set_type, set));
        llvm::DataLayout data_layout(module->getDataLayout());
        size_t mask_size = data_layout.getTypeAllocSize(llvm::Type::getInt8Ty(context));
        llvm::Value* llvm_mask_size = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                            llvm::APInt(32, mask_size));
        llvm::Value* new_el_mask = LLVM::lfortran_calloc(context, *module, *builder, capacity,
                                                          llvm_mask_size);

        llvm::Value* current_capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                                                get_pointer_to_capacity_using_typecode(el_type_code, set));
        idx_ptr = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
            llvm::APInt(32, 0)), idx_ptr);

        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value *cond = builder->CreateICmpSGT(old_capacity, llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), idx_ptr));
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* idx = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), idx_ptr);
            llvm::Function *fn = builder->GetInsertBlock()->getParent();
            llvm::BasicBlock *thenBB = llvm::BasicBlock::Create(context, "then", fn);
            llvm::BasicBlock *elseBB = llvm::BasicBlock::Create(context, "else");
            llvm::BasicBlock *mergeBB = llvm::BasicBlock::Create(context, "ifcont");
            llvm::Value* is_el_set = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context),
                                            llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), el_mask, idx));
            is_el_set = builder->CreateICmpNE(is_el_set,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 0)));
            builder->CreateCondBr(is_el_set, thenBB, elseBB);
            builder->SetInsertPoint(thenBB);
            {
                llvm::Value* el = llvm_utils->list_api->read_item_using_ttype(el_asr_type, el_list, idx,
                        false, module, LLVM::is_llvm_struct(el_asr_type));
                llvm::Value* el_hash = get_el_hash(current_capacity, el, el_asr_type, module);
                this->resolve_collision(current_capacity, el_hash, el, new_el_list,
                               new_el_mask, module, el_asr_type);
                llvm::Value* pos = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr);
                llvm::Value* el_dest = llvm_utils->list_api->read_item_using_ttype(el_asr_type,
                                    new_el_list, pos, false, module, true);
                llvm_utils->deepcopy(set_expr, el, el_dest, el_asr_type, el_asr_type, module);

                llvm::Value* linear_prob_happened = builder->CreateICmpNE(el_hash, pos);
                llvm::Value* set_max_2 = builder->CreateSelect(linear_prob_happened,
                    llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 2)),
                    llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)));
                LLVM::CreateStore(*builder, set_max_2, llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context),
                                                                                new_el_mask, el_hash));
                LLVM::CreateStore(*builder, set_max_2, llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context),
                                                                                new_el_mask, pos));
            }
            builder->CreateBr(mergeBB);

            llvm_utils->start_new_block(elseBB);
            llvm_utils->start_new_block(mergeBB);
            idx = builder->CreateAdd(idx, llvm::ConstantInt::get(
                    llvm::Type::getInt32Ty(context), llvm::APInt(32, 1)));
            LLVM::CreateStore(*builder, idx, idx_ptr);
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);

        llvm_utils->list_api->free_data_using_type(el_type_code, el_list, module);
        llvm_utils->lfortran_free(el_mask);
        LLVM::CreateStore(*builder, llvm_utils->CreateLoad2(llvm_utils->list_api->get_list_type(el_llvm_type,el_type_code, el_type_size), new_el_list), el_list);
        LLVM::CreateStore(*builder, new_el_mask, get_pointer_to_mask(set_type, set));
    }

    void LLVMSetSeparateChaining::rehash(
        ASR::expr_t* set_expr, llvm::Value* set, llvm::Module* module, ASR::ttype_t* el_asr_type) {
        /**
         * C++ equivalent:
         *
         * capacity = 3 * capacity + 1;
         *
         * if( rehash_flag ) {
         *     while( old_capacity > idx ) {
         *         if( el_mask[el_hash] == 1 ) {
         *             write_el_linked_list(old_elems_value[idx]);
         *         }
         *         idx++;
         *     }
         * }
         * else {
         *     // set to old values
         * }
         *
         */
        old_capacity = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        old_occupancy = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        old_number_of_buckets_filled = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        idx_ptr = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        old_elems = llvm_utils->CreateAlloca(llvm::Type::getInt8Ty(context)->getPointerTo());
        old_el_mask = llvm_utils->CreateAlloca(llvm::Type::getInt8Ty(context)->getPointerTo());


        std::string el_type_code = ASRUtils::get_type_code(el_asr_type);
        llvm::Type* el_list_type = llvm_utils->list_api->get_list_type(nullptr, el_type_code, 0);

        llvm::Value* capacity_ptr = get_pointer_to_capacity_using_type(el_list_type, set);
        llvm::Type* set_type = get_set_type(el_type_code, 0, nullptr);
        llvm::Value* occupancy_ptr = get_pointer_to_occupancy(set_type, set);
        llvm::Value* number_of_buckets_filled_ptr = get_pointer_to_number_of_filled_buckets(set_type, set);
        llvm::Value* old_capacity_value = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), capacity_ptr);
        LLVM::CreateStore(*builder, old_capacity_value, old_capacity);
        LLVM::CreateStore(*builder,
                          llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), occupancy_ptr), old_occupancy);
        LLVM::CreateStore(*builder,
            llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), number_of_buckets_filled_ptr),
            old_number_of_buckets_filled
        );
        llvm::Value* old_el_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context), get_pointer_to_mask(set_type, set));
        llvm::Value* old_elems_value = llvm_utils->CreateLoad2(typecode2elstruct[el_type_code]->getPointerTo(), get_pointer_to_elems(set_type, set));
        old_elems_value = builder->CreateBitCast(old_elems_value, llvm::Type::getInt8Ty(context)->getPointerTo());
        LLVM::CreateStore(*builder, old_el_mask_value, old_el_mask);
        LLVM::CreateStore(*builder, old_elems_value, old_elems);

        llvm::Value* capacity = builder->CreateMul(old_capacity_value, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                                                       llvm::APInt(32, 3)));
        capacity = builder->CreateAdd(capacity, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                                                       llvm::APInt(32, 1)));
        set_init_given_initial_capacity(ASRUtils::get_type_code(el_asr_type),
                                         set, module, capacity);

        llvm::Function *fn = builder->GetInsertBlock()->getParent();
        llvm::BasicBlock *thenBB_rehash = llvm::BasicBlock::Create(context, "then", fn);
        llvm::BasicBlock *elseBB_rehash = llvm::BasicBlock::Create(context, "else");
        llvm::BasicBlock *mergeBB_rehash = llvm::BasicBlock::Create(context, "ifcont");
        llvm::Value* rehash_flag = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_rehash_flag(set_type, set));
        builder->CreateCondBr(rehash_flag, thenBB_rehash, elseBB_rehash);

        builder->SetInsertPoint(thenBB_rehash);
        old_elems_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), old_elems);
        old_elems_value = builder->CreateBitCast(old_elems_value,
            typecode2elstruct[ASRUtils::get_type_code(el_asr_type)]->getPointerTo());
        old_el_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context), old_el_mask);
        old_capacity_value = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), old_capacity);
        capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_capacity_using_type(el_list_type, set));
        LLVM::CreateStore(*builder, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), llvm::APInt(32, 0)), idx_ptr);
        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value *cond = builder->CreateICmpSGT(
                                        old_capacity_value,
                                        llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), idx_ptr));
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* itr = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), idx_ptr);
            llvm::Value* el_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context), llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), old_el_mask_value, itr));
            llvm::Value* is_el_set = builder->CreateICmpEQ(el_mask_value,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)));

            llvm_utils->create_if_else(is_el_set, [&]() {
                llvm::Value* srci = llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), old_elems_value, itr);
                write_el_linked_list(set_expr, srci, set, capacity, el_asr_type, module);
            }, [=]() {
            });
            llvm::Value* tmp = builder->CreateAdd(
                        itr,
                        llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
            LLVM::CreateStore(*builder, tmp, idx_ptr);
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);
        builder->CreateBr(mergeBB_rehash);
        llvm_utils->start_new_block(elseBB_rehash);
        {
            LLVM::CreateStore(*builder,
                              llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), old_capacity),
                              get_pointer_to_capacity_using_type(el_list_type, set));
            LLVM::CreateStore(*builder,
                llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), old_occupancy),
                get_pointer_to_occupancy(set_type, set)
            );
            LLVM::CreateStore(*builder,
                llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), old_number_of_buckets_filled),
                get_pointer_to_number_of_filled_buckets(set_type, set)
            );
            LLVM::CreateStore(*builder,
                builder->CreateBitCast(
                    llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context), old_elems),
                    typecode2elstruct[ASRUtils::get_type_code(el_asr_type)]->getPointerTo()
                ),
                get_pointer_to_elems(set_type, set)
            );
            LLVM::CreateStore(*builder,
                              llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context), old_el_mask),
                              get_pointer_to_mask(set_type, set));
        }
        llvm_utils->start_new_block(mergeBB_rehash);
    }

    void LLVMSetSeparateChaining::write_el_linked_list(
        ASR::expr_t* set_expr, llvm::Value* el_ll, llvm::Value* set, llvm::Value* capacity,
        ASR::ttype_t* m_el_type, llvm::Module* module) {
        /**
         * C++ equivalent:
         *
         * while( src_itr != nullptr ) {
         *     resolve_collision_for_write(el_struct[0]);
         *     src_itr = el_struct[1];
         * }
         *
         */

        src_itr = llvm_utils->CreateAlloca(llvm::Type::getInt8Ty(context)->getPointerTo());

        llvm::Type* el_struct_type = typecode2elstruct[ASRUtils::get_type_code(m_el_type)]->getPointerTo();
        LLVM::CreateStore(*builder,
            builder->CreateBitCast(el_ll, llvm::Type::getInt8Ty(context)->getPointerTo()),
            src_itr);
        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");
        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value* cond = builder->CreateICmpNE(
                llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), src_itr),
                llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()));
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* curr_src = builder->CreateBitCast(llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), src_itr),
                el_struct_type);
            llvm::Value* src_el_ptr = llvm_utils->create_gep2(el_struct_type, curr_src, 0);
            llvm::Value* src_el = src_el_ptr;
            if( !LLVM::is_llvm_struct(m_el_type) ) {
                src_el = llvm_utils->CreateLoad2(el_struct_type, src_el_ptr);
            }
            llvm::Value* el_hash = get_el_hash(capacity, src_el, m_el_type, module);
            resolve_collision_for_write(set_expr,
                set, el_hash, src_el, module,
                m_el_type);

            llvm::Value* src_next_ptr = llvm_utils->CreateLoad2(el_struct_type, llvm_utils->create_gep2(el_struct_type, curr_src, 1));
            LLVM::CreateStore(*builder, src_next_ptr, src_itr);
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);
    }

    void LLVMSetLinearProbing::rehash_all_at_once_if_needed(
        ASR::expr_t* set_expr, llvm::Value* set, llvm::Module* module, ASR::ttype_t* el_asr_type) {

        /**
         * C++ equivalent:
         *
         * // this condition will be true with 0 capacity too
         * rehash_condition = 5 * occupancy >= 3 * capacity;
         * if( rehash_condition ) {
         *     rehash();
         * }
         *
         */
        std::string el_type_code = ASRUtils::get_type_code(el_asr_type);
        llvm::Type* set_type = get_set_type(ASRUtils::get_type_code(el_asr_type), 0, nullptr);
        llvm::Value* occupancy = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                                         get_pointer_to_occupancy_using_type(set_type, set));
        llvm::Value* capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                                        get_pointer_to_capacity_using_typecode(el_type_code, set));
        // Threshold hash is chosen from https://en.wikipedia.org/wiki/Hash_table#Load_factor
        // occupancy / capacity >= 0.6 is same as 5 * occupancy >= 3 * capacity
        llvm::Value* occupancy_times_5 = builder->CreateMul(occupancy, llvm::ConstantInt::get(
                                llvm::Type::getInt32Ty(context), llvm::APInt(32, 5)));
        llvm::Value* capacity_times_3 = builder->CreateMul(capacity, llvm::ConstantInt::get(
                                llvm::Type::getInt32Ty(context), llvm::APInt(32, 3)));
        llvm_utils->create_if_else(builder->CreateICmpSGE(occupancy_times_5,
                                    capacity_times_3), [&]() {
            rehash(set_expr, set, module, el_asr_type);
        }, []() {});
    }

    void LLVMSetSeparateChaining::rehash_all_at_once_if_needed(
        ASR::expr_t* set_expr, llvm::Value* set, llvm::Module* module, ASR::ttype_t* el_asr_type) {
        /**
         * C++ equivalent:
         *
         * rehash_condition = rehash_flag && occupancy >= 2 * buckets_filled;
         * if( rehash_condition ) {
         *     rehash();
         * }
         *
         */
        llvm::Type* el_type = typecode2elstruct[ASRUtils::get_type_code(el_asr_type)];
        llvm::Type* set_type = get_set_type(ASRUtils::get_type_code(el_asr_type), 0, el_type);
        llvm::Value* occupancy = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_occupancy(set_type, set));
        llvm::Value* buckets_filled = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_number_of_filled_buckets(set_type, set));
        llvm::Value* rehash_condition = llvm_utils->CreateLoad2(llvm::Type::getInt1Ty(context), get_pointer_to_rehash_flag(set_type, set));
        llvm::Value* buckets_filled_times_2 = builder->CreateMul(buckets_filled,
            llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), llvm::APInt(32, 2)));
        rehash_condition = builder->CreateAnd(rehash_condition,
            builder->CreateICmpSGE(occupancy, buckets_filled_times_2));
        llvm_utils->create_if_else(rehash_condition, [&]() {
            rehash(set_expr, set, module, el_asr_type);
        }, []() {});
    }

    void LLVMSetInterface::write_item(
        ASR::expr_t* set_expr, llvm::Value* set, llvm::Value* el,
        llvm::Module* module, ASR::ttype_t* el_asr_type) {
        rehash_all_at_once_if_needed(set_expr, set, module, el_asr_type);
        std::string el_type_code = ASRUtils::get_type_code(el_asr_type);
        llvm::Value* current_capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                                                get_pointer_to_capacity_using_typecode(el_type_code, set));
        llvm::Value* el_hash = get_el_hash(current_capacity, el, el_asr_type, module);
        this->resolve_collision_for_write(set_expr, set, el_hash, el, module,
                                          el_asr_type);
    }

    void LLVMSetLinearProbing::resolve_collision_for_read_with_bound_check(
        llvm::Value* set, llvm::Value* el_hash, llvm::Value* el,
        llvm::Module* module, ASR::ttype_t* el_asr_type) {

        /**
         * C++ equivalent:
         *
         * el_mask_value = el_mask[el_hash];
         * is_prob_needed = el_mask_value == 1;
         * if( is_prob_needed ) {
         *     is_el_matching = el == el_list[el_hash];
         *     if( is_el_matching ) {
         *         pos = el_hash;
         *     }
         *     else {
         *         exit(1); // el not present
         *     }
         * }
         * else {
         *     resolve_collision(el, for_read=true);  // modifies pos
         * }
         *
         * is_el_matching = el == el_list[pos];
         * if( !is_el_matching ) {
         *     exit(1); // el not present
         * }
         *
         */
        std::string el_type_code = ASRUtils::get_type_code(el_asr_type);
        llvm::Type* set_type = get_set_type(el_type_code, 0, nullptr);
        llvm::Value* el_list = get_el_list(set_type, set);
        llvm::Type* el_list_type = llvm_utils->list_api->get_list_type(nullptr, el_type_code, 0);

        llvm::Value* el_mask = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_mask(set_type, set));
        llvm::Value* capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_capacity_using_type(el_list_type, set));
        pos_ptr = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        llvm::Function *fn = builder->GetInsertBlock()->getParent();
        llvm::BasicBlock *thenBB = llvm::BasicBlock::Create(context, "then", fn);
        llvm::BasicBlock *elseBB = llvm::BasicBlock::Create(context, "else");
        llvm::BasicBlock *mergeBB = llvm::BasicBlock::Create(context, "ifcont");
        llvm::Value* el_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context), llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), el_mask, el_hash));
        llvm::Value* is_prob_not_needed = builder->CreateICmpEQ(el_mask_value,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)));
        builder->CreateCondBr(is_prob_not_needed, thenBB, elseBB);
        builder->SetInsertPoint(thenBB);
        {
            // reasoning for this check explained in
            // LLVMDictOptimizedLinearProbing::resolve_collision_for_read_with_bound_check
            llvm::Value* is_el_matching = llvm_utils->is_equal_by_value(el,
                llvm_utils->list_api->read_item_using_ttype(el_asr_type, el_list, el_hash, false, module,
                    LLVM::is_llvm_struct(el_asr_type)), module, el_asr_type);

            llvm_utils->create_if_else(is_el_matching, [=]() {
                LLVM::CreateStore(*builder, el_hash, pos_ptr);
            }, [&]() {
                std::string message = "The set does not contain the specified element";
                llvm::Value *fmt_ptr = LCompilers::create_global_string_ptr(context, *module, *builder, "KeyError: %s\n");
                llvm::Value *fmt_ptr2 = LCompilers::create_global_string_ptr(context, *module, *builder, message);
                print_error(context, *module, *builder, {fmt_ptr, fmt_ptr2});
                int exit_code_int = 1;
                llvm::Value *exit_code = llvm::ConstantInt::get(context,
                        llvm::APInt(32, exit_code_int));
                exit(context, *module, *builder, exit_code);
            });
        }
        builder->CreateBr(mergeBB);
        llvm_utils->start_new_block(elseBB);
        {
            this->resolve_collision(capacity, el_hash, el, el_list, el_mask,
                                    module, el_asr_type, true);
        }
        llvm_utils->start_new_block(mergeBB);
        llvm::Value* pos = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr);
        // Check if the actual element is present or not
        llvm::Value* is_el_matching = llvm_utils->is_equal_by_value(el,
                llvm_utils->list_api->read_item_using_ttype(el_asr_type, el_list, pos, false, module,
                    LLVM::is_llvm_struct(el_asr_type)), module, el_asr_type);

        llvm_utils->create_if_else(is_el_matching, []() {}, [&]() {
            std::string message = "The set does not contain the specified element";
            llvm::Value *fmt_ptr = LCompilers::create_global_string_ptr(context, *module, *builder, "KeyError: %s\n");
            llvm::Value *fmt_ptr2 = LCompilers::create_global_string_ptr(context, *module, *builder, message);
            print_error(context, *module, *builder, {fmt_ptr, fmt_ptr2});
            int exit_code_int = 1;
            llvm::Value *exit_code = llvm::ConstantInt::get(context,
                    llvm::APInt(32, exit_code_int));
            exit(context, *module, *builder, exit_code);
        });
    }

    void LLVMSetSeparateChaining::resolve_collision_for_read_with_bound_check(
        llvm::Value* set, llvm::Value* el_hash, llvm::Value* el,
        llvm::Module* module, ASR::ttype_t* el_asr_type) {
        /**
         * C++ equivalent:
         *
         * resolve_collision(el);   // modified chain_itr
         * does_el_exist = el_mask[el_hash] == 1 && chain_itr != nullptr;
         * if( !does_el_exist ) {
         *     exit(1); // KeyError
         * }
         *
         */
        std::string el_type_code = ASRUtils::get_type_code(el_asr_type);
        llvm::Type* el_struct_type = typecode2elstruct[el_type_code];
        llvm::Type* set_type = get_set_type(el_type_code, 0, el_struct_type);
        llvm::Value* elems = llvm_utils->CreateLoad2(el_struct_type->getPointerTo(), get_pointer_to_elems(set_type, set));
        llvm::Value* el_linked_list = llvm_utils->create_ptr_gep2(el_struct_type, elems, el_hash);
        llvm::Value* el_mask = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_mask(set_type, set));
        this->resolve_collision(el_hash, el, el_linked_list,
                                el_struct_type, el_mask, module, el_asr_type);
        llvm::Value* el_mask_value = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context), llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), el_mask, el_hash));
        llvm::Value* does_el_exist = builder->CreateICmpEQ(el_mask_value,
            llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)));
        does_el_exist = builder->CreateAnd(does_el_exist,
            builder->CreateICmpNE(llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), chain_itr),
            llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()))
        );

        llvm_utils->create_if_else(does_el_exist, []() {}, [&]() {
            std::string message = "The set does not contain the specified element";
            llvm::Value *fmt_ptr = LCompilers::create_global_string_ptr(context, *module, *builder, "KeyError: %s\n");
            llvm::Value *fmt_ptr2 = LCompilers::create_global_string_ptr(context, *module, *builder, message);
            print_error(context, *module, *builder, {fmt_ptr, fmt_ptr2});
            int exit_code_int = 1;
            llvm::Value *exit_code = llvm::ConstantInt::get(context,
                    llvm::APInt(32, exit_code_int));
            exit(context, *module, *builder, exit_code);
        });
    }

    void LLVMSetLinearProbing::remove_item(
        llvm::Value* set, llvm::Value* el,
        llvm::Module* module, ASR::ttype_t* el_asr_type) {
        /**
         * C++ equivalent:
         *
         * resolve_collision_for_read(el);  // modifies pos
         * el_mask[pos] = 3;    // tombstone marker
         * occupancy -= 1;
         */

        std::string el_type_code = ASRUtils::get_type_code(el_asr_type);
        llvm::Type* el_list_type = llvm_utils->list_api->get_list_type(nullptr, el_type_code, 0);
        llvm::Value* current_capacity = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_capacity_using_type(el_list_type, set));
        llvm::Value* el_hash = get_el_hash(current_capacity, el, el_asr_type, module);
        this->resolve_collision_for_read_with_bound_check(set, el_hash, el, module, el_asr_type);
        llvm::Value* pos = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), pos_ptr);
        llvm::Type* set_type = get_set_type(el_type_code, 0, nullptr); 
        llvm::Value* el_mask = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_mask(set_type, set));
        llvm::Value* el_mask_i = llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), el_mask, pos);
        llvm::Value* tombstone_marker = llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 3));
        LLVM::CreateStore(*builder, tombstone_marker, el_mask_i);
        llvm::Value* occupancy_ptr = get_pointer_to_occupancy(set_type, set);
        llvm::Value* occupancy = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), occupancy_ptr);
        occupancy = builder->CreateSub(occupancy, llvm::ConstantInt::get(
                        llvm::Type::getInt32Ty(context), llvm::APInt(32, 1)));
        LLVM::CreateStore(*builder, occupancy, occupancy_ptr);
    }

    void LLVMSetSeparateChaining::remove_item(
        llvm::Value* set, llvm::Value* el,
        llvm::Module* module, ASR::ttype_t* el_asr_type) {
        /**
         * C++ equivalent:
         *
         * // modifies chain_itr and chain_itr_prev
         * resolve_collision_for_read_with_bound_check(el);
         *
         * if(chain_itr_prev != nullptr) {
         *     chain_itr_prev[1] = chain_itr[1]; // next
         * }
         * else {
         *     // this linked list is now empty
         *     el_mask[el_hash] = 0;
         *     num_buckets_filled--;
         * }
         *
         * occupancy--;
         *
         */

        std::string el_type_code = ASRUtils::get_type_code(el_asr_type);
        llvm::Type* el_list_type = llvm_utils->list_api->get_list_type(nullptr, el_type_code, 0);
        llvm::Value* current_capacity = llvm_utils->CreateLoad2(
            llvm::Type::getInt32Ty(context), get_pointer_to_capacity_using_type(el_list_type, set));
        llvm::Value* el_hash = get_el_hash(current_capacity, el, el_asr_type, module);
        this->resolve_collision_for_read_with_bound_check(set, el_hash, el, module, el_asr_type);
        llvm::Type* set_type = get_set_type(el_type_code, 0, nullptr);
        llvm::Value* prev = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), chain_itr_prev);
        llvm::Value* found = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), chain_itr);

        llvm::Function *fn = builder->GetInsertBlock()->getParent();
        llvm::BasicBlock *thenBB = llvm::BasicBlock::Create(context, "then", fn);
        llvm::BasicBlock *elseBB = llvm::BasicBlock::Create(context, "else");
        llvm::BasicBlock *mergeBB = llvm::BasicBlock::Create(context, "ifcont");

        builder->CreateCondBr(
            builder->CreateICmpNE(prev, llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo())),
            thenBB, elseBB
        );
        builder->SetInsertPoint(thenBB);
        {
            llvm::Type* el_struct_type = typecode2elstruct[ASRUtils::get_type_code(el_asr_type)];
            found = builder->CreateBitCast(found, el_struct_type->getPointerTo());
            llvm::Value* found_next = llvm_utils->CreateLoad2(el_struct_type, llvm_utils->create_gep2(el_struct_type, found, 1));
            prev = builder->CreateBitCast(prev, el_struct_type->getPointerTo());
            LLVM::CreateStore(*builder, found_next, llvm_utils->create_gep2(el_struct_type, prev, 1));
        }
        builder->CreateBr(mergeBB);
        llvm_utils->start_new_block(elseBB);
        {
            llvm::Value* el_mask = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_mask(set_type, set));
            LLVM::CreateStore(
                *builder,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 0)),
                llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), el_mask, el_hash));
            llvm::Value* num_buckets_filled_ptr = get_pointer_to_number_of_filled_buckets(set_type, set);
            llvm::Value* num_buckets_filled = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), num_buckets_filled_ptr);
            num_buckets_filled = builder->CreateSub(num_buckets_filled, llvm::ConstantInt::get(
                        llvm::Type::getInt32Ty(context), llvm::APInt(32, 1)));
            LLVM::CreateStore(*builder, num_buckets_filled, num_buckets_filled_ptr);
        }
        llvm_utils->start_new_block(mergeBB);
        llvm::Value* occupancy_ptr = get_pointer_to_occupancy(set_type, set);
        llvm::Value* occupancy = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), occupancy_ptr);
        occupancy = builder->CreateSub(occupancy, llvm::ConstantInt::get(
                        llvm::Type::getInt32Ty(context), llvm::APInt(32, 1)));
        LLVM::CreateStore(*builder, occupancy, occupancy_ptr);
    }

    void LLVMSetLinearProbing::set_deepcopy(
        ASR::expr_t* set_expr,
        llvm::Value* src, llvm::Value* dest,
        ASR::Set_t* set_type, llvm::Module* module) {
        LCOMPILERS_ASSERT(src->getType() == dest->getType());
        std::string el_type_code = ASRUtils::get_type_code(set_type->m_type);
        llvm::Type* set_type_ = get_set_type(el_type_code, 0, nullptr);
        llvm::Value* src_occupancy = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                                         get_pointer_to_occupancy(set_type_, src));
        llvm::Value* dest_occupancy_ptr = get_pointer_to_occupancy(set_type_, dest);
        LLVM::CreateStore(*builder, src_occupancy, dest_occupancy_ptr);

        llvm::Value* src_el_list = get_el_list(set_type_, src);
        llvm::Value* dest_el_list = get_el_list(set_type_, dest);
        llvm_utils->list_api->list_deepcopy(set_expr, src_el_list, dest_el_list,
                                            set_type->m_type, module);

        llvm::Value* src_el_mask = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(),
                                                           get_pointer_to_mask(set_type_, src));
        llvm::Value* dest_el_mask_ptr = get_pointer_to_mask(set_type_, dest);
        llvm::DataLayout data_layout(module->getDataLayout());
        size_t mask_size = data_layout.getTypeAllocSize(llvm::Type::getInt8Ty(context));
        llvm::Value* llvm_mask_size = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                            llvm::APInt(32, mask_size));
        llvm::Value* src_capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context),
                                                            get_pointer_to_capacity_using_typecode(el_type_code, src));
        llvm::Value* dest_el_mask = LLVM::lfortran_calloc(context, *module, *builder, src_capacity,
                                                      llvm_mask_size);
        builder->CreateMemCpy(dest_el_mask, llvm::MaybeAlign(), src_el_mask,
                              llvm::MaybeAlign(), builder->CreateMul(src_capacity, llvm_mask_size));
        LLVM::CreateStore(*builder, dest_el_mask, dest_el_mask_ptr);
    }

    void LLVMSetSeparateChaining::set_deepcopy(
        ASR::expr_t* set_expr, llvm::Value* src, llvm::Value* dest,
        ASR::Set_t* set_type, llvm::Module* module) {

        std::string el_type_code = ASRUtils::get_type_code(set_type->m_type);
        llvm::Type* el_list_type = llvm_utils->list_api->get_list_type(nullptr, el_type_code, 0);
        llvm::Type* set_type_ = get_set_type(el_type_code, 0, nullptr);

        llvm::Value* src_occupancy = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_occupancy(set_type_, src));
        llvm::Value* src_filled_buckets = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_number_of_filled_buckets(set_type_, src));
        llvm::Value* src_capacity = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_capacity_using_type(el_list_type, src));
        llvm::Value* src_el_mask = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), get_pointer_to_mask(set_type_, src));
        llvm::Value* src_rehash_flag = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_rehash_flag(set_type_, src));
        LLVM::CreateStore(*builder, src_occupancy, get_pointer_to_occupancy(set_type_, dest));
        LLVM::CreateStore(*builder, src_filled_buckets, get_pointer_to_number_of_filled_buckets(set_type_, dest));
        LLVM::CreateStore(*builder, src_capacity, get_pointer_to_capacity_using_type(el_list_type, dest));
        LLVM::CreateStore(*builder, src_rehash_flag, get_pointer_to_rehash_flag(set_type_, dest));
        llvm::DataLayout data_layout(module->getDataLayout());
        size_t mask_size = data_layout.getTypeAllocSize(llvm::Type::getInt8Ty(context));
        llvm::Value* llvm_mask_size = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                            llvm::APInt(32, mask_size));
        llvm::Value* malloc_size = builder->CreateMul(src_capacity, llvm_mask_size);
        llvm::Value* dest_el_mask = LLVM::lfortran_malloc(context, *module, *builder, malloc_size);
        LLVM::CreateStore(*builder, dest_el_mask, get_pointer_to_mask(set_type_, dest));

        // number of elements to be copied = capacity + (occupancy - filled_buckets)
        malloc_size = builder->CreateSub(src_occupancy, src_filled_buckets);
        malloc_size = builder->CreateAdd(src_capacity, malloc_size);
        llvm::Type* el_struct_type = typecode2elstruct[ASRUtils::get_type_code(set_type->m_type)];
        size_t el_struct_size = data_layout.getTypeAllocSize(el_struct_type);
        llvm::Value* llvm_el_struct_size = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), llvm::APInt(32, el_struct_size));
        malloc_size = builder->CreateMul(malloc_size, llvm_el_struct_size);
        llvm::Value* dest_elems = LLVM::lfortran_malloc(context, *module, *builder, malloc_size);
        dest_elems = builder->CreateBitCast(dest_elems, el_struct_type->getPointerTo());
        copy_itr = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        next_ptr = llvm_utils->CreateAlloca(llvm::Type::getInt32Ty(context));
        llvm::Value* llvm_zero = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), llvm::APInt(32, 0));
        LLVM::CreateStore(*builder, llvm_zero, copy_itr);
        LLVM::CreateStore(*builder, src_capacity, next_ptr);

        llvm::Value* src_elems = llvm_utils->CreateLoad2(el_struct_type->getPointerTo(), get_pointer_to_elems(set_type_, src));
        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");

        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value* cond = builder->CreateICmpSGT(
                src_capacity, llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), copy_itr));
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* itr = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), copy_itr);
            llvm::Value* el_mask_value = llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context), llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), src_el_mask, itr));
            LLVM::CreateStore(*builder, el_mask_value,
                llvm_utils->create_ptr_gep2(llvm::Type::getInt8Ty(context), dest_el_mask, itr));
            llvm::Value* is_el_set = builder->CreateICmpEQ(el_mask_value,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), llvm::APInt(8, 1)));

            llvm_utils->create_if_else(is_el_set, [&]() {
                llvm::Value* srci = llvm_utils->create_ptr_gep2(el_struct_type, src_elems, itr);
                llvm::Value* desti = llvm_utils->create_ptr_gep2(el_struct_type, dest_elems, itr);
                deepcopy_el_linked_list(set_expr, srci, desti, dest_elems,
                    set_type, module);
            }, []() {});
            llvm::Value* tmp = builder->CreateAdd(
                        itr,
                        llvm::ConstantInt::get(context, llvm::APInt(32, 1)));
            LLVM::CreateStore(*builder, tmp, copy_itr);
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);
        LLVM::CreateStore(*builder, dest_elems, get_pointer_to_elems(set_type_, dest));
    }

    void LLVMSetSeparateChaining::deepcopy_el_linked_list(
        ASR::expr_t* set_expr, llvm::Value* srci, llvm::Value* desti, llvm::Value* dest_elems,
        ASR::Set_t* set_type, llvm::Module* module) {
        /**
         * C++ equivalent:
         *
         * // memory allocation done before calling this function
         *
         * while( src_itr != nullptr ) {
         *     deepcopy(src_el, curr_dest_ptr);
         *     src_itr = src_itr_next;
         *     if( src_next_exists ) {
         *         *next_ptr = *next_ptr + 1;
         *         curr_dest[1] = &dest_elems[*next_ptr];
         *         curr_dest = *curr_dest[1];
         *     }
         *     else {
         *         curr_dest[1] = nullptr;
         *     }
         * }
         *
         */
        src_itr = llvm_utils->CreateAlloca(llvm::Type::getInt8Ty(context)->getPointerTo());
        dest_itr = llvm_utils->CreateAlloca(llvm::Type::getInt8Ty(context)->getPointerTo());

        llvm::Type* el_struct_type = typecode2elstruct[ASRUtils::get_type_code(set_type->m_type)]->getPointerTo();
        LLVM::CreateStore(*builder,
            builder->CreateBitCast(srci, llvm::Type::getInt8Ty(context)->getPointerTo()),
            src_itr);
        LLVM::CreateStore(*builder,
            builder->CreateBitCast(desti, llvm::Type::getInt8Ty(context)->getPointerTo()),
            dest_itr);
        llvm::BasicBlock *loophead = llvm::BasicBlock::Create(context, "loop.head");
        llvm::BasicBlock *loopbody = llvm::BasicBlock::Create(context, "loop.body");
        llvm::BasicBlock *loopend = llvm::BasicBlock::Create(context, "loop.end");
        // head
        llvm_utils->start_new_block(loophead);
        {
            llvm::Value* cond = builder->CreateICmpNE(
                llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), src_itr),
                llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()));
            builder->CreateCondBr(cond, loopbody, loopend);
        }

        // body
        llvm_utils->start_new_block(loopbody);
        {
            llvm::Value* curr_src = builder->CreateBitCast(llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), src_itr),
                el_struct_type);
            llvm::Value* curr_dest = builder->CreateBitCast(llvm_utils->CreateLoad2(llvm::Type::getInt8Ty(context)->getPointerTo(), dest_itr),
                el_struct_type);
            llvm::Value* src_el_ptr = llvm_utils->create_gep2(el_struct_type, curr_src, 0);
            llvm::Value *src_el = src_el_ptr;
            if( !LLVM::is_llvm_struct(set_type->m_type) ) {
                src_el = llvm_utils->CreateLoad2(el_struct_type, src_el_ptr);
            }
            llvm::Value* dest_el_ptr = llvm_utils->create_gep2(el_struct_type, curr_dest, 0);
            llvm_utils->deepcopy(set_expr, src_el, dest_el_ptr, set_type->m_type, set_type->m_type, module);

            llvm::Value* src_next_ptr = llvm_utils->CreateLoad2(
                el_struct_type, llvm_utils->create_gep2(el_struct_type, curr_src, 1));
            llvm::Value* curr_dest_next_ptr = llvm_utils->create_gep2(el_struct_type, curr_dest, 1);
            LLVM::CreateStore(*builder, src_next_ptr, src_itr);

            llvm::Value* src_next_exists = builder->CreateICmpNE(src_next_ptr,
                llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()));
            llvm_utils->create_if_else(src_next_exists, [&]() {
                llvm::Value* next_idx = llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), next_ptr);
                llvm::Value* dest_next_ptr = llvm_utils->create_ptr_gep2(el_struct_type, dest_elems, next_idx);
                dest_next_ptr = builder->CreateBitCast(dest_next_ptr, llvm::Type::getInt8Ty(context)->getPointerTo());
                LLVM::CreateStore(*builder, dest_next_ptr, curr_dest_next_ptr);
                LLVM::CreateStore(*builder, dest_next_ptr, dest_itr);
                next_idx = builder->CreateAdd(next_idx, llvm::ConstantInt::get(llvm::Type::getInt32Ty(context),
                                              llvm::APInt(32, 1)));
                LLVM::CreateStore(*builder, next_idx, next_ptr);
            }, [&]() {
                LLVM::CreateStore(*builder,
                    llvm::ConstantPointerNull::get(llvm::Type::getInt8Ty(context)->getPointerTo()),
                    curr_dest_next_ptr
                );
            });
        }

        builder->CreateBr(loophead);

        // end
        llvm_utils->start_new_block(loopend);
    }

    void LLVMSetLinearProbing::free_data(std::string& el_type_code, llvm::Value* set, llvm::Module* module) {
        llvm::Type* set_type = get_set_type(el_type_code, 0, nullptr);
        llvm::Value* el_list = get_el_list(set_type, set);
        llvm_utils->list_api->free_data_using_type(el_type_code, el_list, module);
        llvm::Value* el_mask = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context)->getPointerTo(),
            get_pointer_to_mask(set_type, set));
        llvm_utils->lfortran_free(el_mask);
    }

    void LLVMSetSeparateChaining::free_data(std::string& el_type_code, llvm::Value* set, llvm::Module* module) {
        (void)module;
        llvm::Type* set_type = get_set_type(el_type_code, 0, nullptr);
        llvm::Value* elems = llvm_utils->CreateLoad2(
            typecode2elstruct[el_type_code]->getPointerTo(),
            get_pointer_to_elems(set_type, set));
        llvm_utils->lfortran_free(elems);
        llvm::Value* el_mask = llvm_utils->CreateLoad2(
            llvm::Type::getInt8Ty(context)->getPointerTo(),
            get_pointer_to_mask(set_type, set));
        llvm_utils->lfortran_free(el_mask);
    }

    llvm::Value* LLVMSetInterface::len(llvm::Type* type, llvm::Value* set) {
        return llvm_utils->CreateLoad2(llvm::Type::getInt32Ty(context), get_pointer_to_occupancy(type, set));
    }

    llvm::Constant* LLVMStruct::get_pointer_to_method(ASR::symbol_t* struct_sym, llvm::Module* module)
    {
        if (newclass2vtab.find(struct_sym) == newclass2vtab.end()) {
            create_new_vtable_for_struct_type(struct_sym, module);
        }
        llvm::Constant* vtable = newclass2vtab.at(struct_sym);
        llvm::Type* vtab_type = newclass2vtabtype.at(struct_sym);
        llvm::Value* zero = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 0);
        llvm::Value* two  = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 2);

        llvm::Constant* gep = llvm::ConstantExpr::getInBoundsGetElementPtr(
            vtab_type,
            vtable,
            {zero, zero, two}
        );
        gep = llvm::ConstantExpr::getBitCast(gep, llvm_utils->vptr_type);
        return gep;
    }

    llvm::Function* LLVMStruct::get_struct_copy_function(ASR::symbol_t* struct_sym, llvm::Module* module)
    {
        struct_sym = ASRUtils::symbol_get_past_external(struct_sym);
        create_new_vtable_for_struct_type(struct_sym, module);
        auto it = newclass2copyfn.find(struct_sym);
        LCOMPILERS_ASSERT_MSG(it != newclass2copyfn.end(),
            "no copy function for an unlimited polymorphic type");
        return it->second;
    }

    llvm::Function* LLVMStruct::get_struct_value_copy_function(ASR::symbol_t* struct_sym, llvm::Module* module)
    {
        struct_sym = ASRUtils::symbol_get_past_external(struct_sym);
        create_new_vtable_for_struct_type(struct_sym, module);
        auto it = newclass2valuecopyfn.find(struct_sym);
        LCOMPILERS_ASSERT_MSG(it != newclass2valuecopyfn.end(),
            "no value copy function for an unlimited polymorphic type");
        return it->second;
    }

    void LLVMStruct::call_struct_copy(llvm::Value* vptr, llvm::Value* source,
            llvm::Value* destination, llvm::Value* finalize_dest,
            bool initialize_storage, bool defined_components)
    {
        std::vector<llvm::Value*> args = {
            builder->CreateBitCast(source, llvm_utils->i8_ptr),
            builder->CreateBitCast(destination, llvm_utils->i8_ptr)};
        auto* table = builder->CreateBitCast(vptr, llvm_utils->i8_ptr->getPointerTo());
        if (initialize_storage || defined_components) {
            llvm::Type* i1 = llvm::Type::getInt1Ty(context);
            args.push_back(llvm::ConstantInt::get(i1, initialize_storage));
            args.push_back(llvm::ConstantInt::get(i1, defined_components));
            args.push_back(finalize_dest);
            llvm::FunctionType* fnTy = llvm_utils->struct_value_copy_functype;
            auto* entry = llvm_utils->CreateLoad2(llvm_utils->i8_ptr,
                llvm_utils->create_ptr_gep2(llvm_utils->i8_ptr, table, -2));
            builder->CreateCall(fnTy, builder->CreateBitCast(entry, fnTy->getPointerTo()), args);
            return;
        }
        args.push_back(finalize_dest);
        llvm::FunctionType* fnTy = llvm_utils->struct_copy_functype;
        auto* entry = llvm_utils->CreateLoad2(llvm_utils->i8_ptr,
            llvm_utils->create_ptr_gep2(llvm_utils->i8_ptr, table, 0));
        builder->CreateCall(fnTy, builder->CreateBitCast(entry, fnTy->getPointerTo()), args);
    }

    llvm::Value* LLVMUtils::get_type_identifier_for_polymorphic_type(
            ASR::expr_t* arg, llvm::Value* arg_val, ASR::symbol_t* struct_sym,
            llvm::Module* module, int class_type_id) {
        struct_sym = ASRUtils::symbol_get_past_external(struct_sym);
        ASR::ttype_t* arg_type = ASRUtils::expr_type(arg);
        ASR::ttype_t* core_type = ASRUtils::type_get_past_allocatable_pointer(arg_type);
        if (ASRUtils::is_class_type(core_type)) {
            llvm::Type* class_type = getClassType(
                ASR::down_cast<ASR::Struct_t>(struct_sym), false);
            if (ASRUtils::is_allocatable(arg_type) ||
                ASR::is_a<ASR::Pointer_t>(*arg_type)) {
                arg_val = CreateLoad2(class_type->getPointerTo(), arg_val);
            }
            llvm::Value* id_ptr = create_gep2(class_type, arg_val, 0);
            llvm::Type* field0_type = llvm::cast<llvm::StructType>(class_type)->getElementType(0);
            return CreateLoad2(field0_type, id_ptr);
        }
        // Non-polymorphic derived type: use the static type's identifier.
        if (compiler_options.new_classes) {
            return struct_api->get_pointer_to_method(struct_sym, module);
        }
        return llvm::ConstantInt::get(getIntType(8),
            llvm::APInt(64, class_type_id));
    }

    void LLVMStruct::store_class_vptr(ASR::symbol_t* struct_sym, llvm::Value* ptr, llvm::Module* module)
    {
        struct_sym = ASRUtils::symbol_get_past_external(struct_sym);
        LCOMPILERS_ASSERT(ASR::is_a<ASR::Struct_t>(*struct_sym));

        if (ASRUtils::is_unlimited_polymorphic_type(struct_sym)) {
            return;
        }
        // Store Default vptr (Points to first Virtual function)
        llvm::Value* v_ptr = builder->CreateBitCast(ptr, llvm_utils->vptr_type->getPointerTo());
        llvm::Constant* ptr_to_method = get_pointer_to_method(struct_sym, module);
        builder->CreateStore(ptr_to_method, v_ptr);
    }
    void LLVMStruct::store_class_struct(ASR::Struct_t* const class_sym, llvm::Value* const class_ptr, llvm::Value* const struct_ptr){
        LCOMPILERS_ASSERT(class_sym && class_ptr && struct_ptr)
        llvm::Value* const struct_gep_out_of_class = llvm_utils->CreateGEP2(llvm_utils->getClassType(class_sym), class_ptr, 1);
        builder->CreateStore(struct_ptr, struct_gep_out_of_class);
    }
    
    llvm::Value* LLVMStruct::create_class_view(ASR::Struct_t* const class_symbol,
            llvm::Value* const viewed_struct, llvm::Value* vptr){
        // Allocate the class view in the entry block so accesses in a loop reuse it.
        llvm::Value* const allocated_class_structure = llvm_utils->CreateAlloca(llvm_utils->getClassType(class_symbol));
        if (vptr) {
            if (vptr->getType() != llvm_utils->vptr_type) {
                vptr = builder->CreateBitCast(vptr, llvm_utils->vptr_type);
            }
            llvm::Value* v_ptr = builder->CreateBitCast(
                allocated_class_structure, llvm_utils->vptr_type->getPointerTo());
            builder->CreateStore(vptr, v_ptr);
        } else {
            store_class_vptr(&class_symbol->base, allocated_class_structure, llvm_utils->module);
        }
        store_class_struct(class_symbol, allocated_class_structure, viewed_struct);
        return allocated_class_structure;

    }

    void LLVMStruct::allocate_array_of_classes(ASR::Struct_t* const class_symbol, 
        [[maybe_unused]] ASR::StructType_t* const struct_type, 
        llvm::Value* const array_data_ptr, llvm::Value* const size, 
        ASR::symbol_t* allocated_subclass, const bool realloc){
        LCOMPILERS_ASSERT(class_symbol && struct_type && array_data_ptr && size)
        LCOMPILERS_ASSERT_MSG(ASRUtils::is_class_type(&struct_type->base), "Only operate on class type")
        llvm_utils->validate_llvm_SSA(llvm_utils->getClassType(class_symbol, true)->getPointerTo(), array_data_ptr);
        
        llvm::Type* const llvm_class_type = llvm_utils->getClassType(class_symbol);
        
        // Use allocated_subclass for data sizing if provided, otherwise fall back to class_symbol
        ASR::Struct_t* data_type_struct = class_symbol;
        if (allocated_subclass) {
            data_type_struct = ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(allocated_subclass));
        }
        llvm::Type* const llvm_underlying_struct_type = llvm_utils->getStructType(data_type_struct, llvm_utils->module);
        
        // Step 1: ONE class wrapper, stored in array_data_ptr after Step 2.
        // An array that is reallocated keeps its wrapper, and its data is
        // resized below, so that neither of them leaks.
        const int64_t class_wrapper_size = llvm::DataLayout(llvm_utils->module->getDataLayout()).getTypeAllocSize(llvm_class_type);
        llvm::Type* const class_wrapper_ptr_type = llvm_class_type->getPointerTo();
        auto allocate_class_wrapper = [&]() -> llvm::Value* {
            llvm::Value* wrapper_mem = LLVM::lfortran_malloc(context, *llvm_utils->module, *builder,
                llvm::ConstantInt::get(context, llvm::APInt(64, class_wrapper_size)));
            builder->CreateMemSet(wrapper_mem, llvm::ConstantInt::get(context, llvm::APInt(8, 0)),
                class_wrapper_size, llvm::MaybeAlign());
            return builder->CreateBitCast(wrapper_mem, class_wrapper_ptr_type);
        };
        llvm::Value* class_wrapper = nullptr;
        llvm::Value* existing_data = nullptr;
        if (realloc) {
            llvm::Value* wrapper_var = llvm_utils->CreateAlloca(class_wrapper_ptr_type,
                nullptr, "realloc_class_wrapper");
            llvm::Value* data_var = llvm_utils->CreateAlloca(llvm_utils->i8_ptr,
                nullptr, "realloc_class_data");
            llvm::Value* old_wrapper = builder->CreateLoad(class_wrapper_ptr_type, array_data_ptr);
            llvm::Value* has_wrapper = builder->CreateICmpNE(old_wrapper,
                llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(class_wrapper_ptr_type)));
            llvm_utils->create_if_else(has_wrapper, [&]() {
                llvm::Type* existing_load_type = ASRUtils::is_unlimited_polymorphic_type(class_symbol)
                    ? llvm_utils->i8_ptr
                    : llvm_utils->getStructType(class_symbol, llvm_utils->module)->getPointerTo();
                llvm::Value* old_data = builder->CreateLoad(existing_load_type,
                    llvm_utils->CreateGEP2(llvm_class_type, old_wrapper, 1));
                builder->CreateStore(old_wrapper, wrapper_var);
                builder->CreateStore(builder->CreateBitCast(old_data, llvm_utils->i8_ptr), data_var);
            }, [&]() {
                builder->CreateStore(allocate_class_wrapper(), wrapper_var);
                builder->CreateStore(llvm::ConstantPointerNull::get(
                    llvm::cast<llvm::PointerType>(llvm_utils->i8_ptr)), data_var);
            });
            class_wrapper = builder->CreateLoad(class_wrapper_ptr_type, wrapper_var);
            existing_data = builder->CreateLoad(llvm_utils->i8_ptr, data_var);
        }
        
        // Step 2: Allocate the underlying data array using proper subclass size
        const int64_t underlying_struct_alloc_size = llvm::DataLayout(llvm_utils->module->getDataLayout()).getTypeAllocSize(llvm_underlying_struct_type);
        llvm::Value* const total_bytes_to_alloc = builder->CreateMul(
                                                llvm_utils->convert_kind(size, llvm::Type::getInt64Ty(context)), 
                                                llvm::ConstantInt::get(context, llvm::APInt(64, underlying_struct_alloc_size)));
        llvm::Value* data_mem = nullptr;
        if (realloc) {
            data_mem = LLVM::lfortran_realloc(context, *llvm_utils->module, *builder, existing_data, total_bytes_to_alloc);
        } else {
            data_mem = LLVM::lfortran_malloc(context, *llvm_utils->module, *builder, total_bytes_to_alloc);
        }
        // The wrapper is allocated and stored once the data is allocated, so
        // that a failed allocation leaves the array unallocated.
        llvm_utils->check_allocation(data_mem, total_bytes_to_alloc);
        builder->CreateMemSet(data_mem, llvm::ConstantInt::get(context, llvm::APInt(8, 0)),
            total_bytes_to_alloc, llvm::MaybeAlign());
        if (!realloc) {
            class_wrapper = allocate_class_wrapper();
        }
        builder->CreateStore(class_wrapper, array_data_ptr);
        
        llvm::Value* data_field_ptr = llvm_utils->CreateGEP2(llvm_class_type, class_wrapper, 1);
        llvm::Value* bitcasted_data = data_mem;
        if (!ASRUtils::is_unlimited_polymorphic_type(class_symbol)) {
            llvm::Type* const base_struct_type = llvm_utils->getStructType(
                class_symbol, llvm_utils->module);
            bitcasted_data = builder->CreateBitCast(
                data_mem, base_struct_type->getPointerTo());
        }
        builder->CreateStore(bitcasted_data, data_field_ptr);
        
        // Step 4: Store vptr for the allocated subclass type (or fall back to class_symbol)
        if (allocated_subclass) {
            store_class_vptr(ASRUtils::symbol_get_past_external(allocated_subclass), class_wrapper, llvm_utils->module);
        } else {
            store_class_vptr(&class_symbol->base, class_wrapper, llvm_utils->module);
        }
    }

    void LLVMStruct::allocate_array_of_unlimited_polymorphic_type(
            ASR::Struct_t* class_symbol, ASR::StructType_t* /*struct_type*/,
            llvm::Value* array_data_ptr, llvm::Value* size,
            ASR::ttype_t* alloc_type, bool realloc, llvm::Module* module,
            llvm::Value* string_len) {
        LCOMPILERS_ASSERT(class_symbol && array_data_ptr && size && alloc_type);

        llvm::Type* const llvm_class_type = llvm_utils->getClassType(class_symbol);

        // Get the LLVM type for the element type
        int kind = ASRUtils::extract_kind_from_ttype_t(alloc_type);
        llvm::Type* llvm_element_type = nullptr;
        bool is_string_type = false;
        if (ASR::is_a<ASR::Integer_t>(*alloc_type)) {
            llvm_element_type = llvm_utils->getIntType(kind);
        } else if (ASR::is_a<ASR::Real_t>(*alloc_type)) {
            llvm_element_type = llvm_utils->getFPType(kind);
        } else if (ASR::is_a<ASR::Complex_t>(*alloc_type)) {
            llvm_element_type = llvm_utils->getComplexType(kind);
        } else if (ASR::is_a<ASR::Logical_t>(*alloc_type)) {
            llvm_element_type = llvm_utils->getIntType(kind);
        } else if (ASR::is_a<ASR::String_t>(*alloc_type)) {
            llvm_element_type = llvm_utils->string_descriptor;
            is_string_type = true;
        } else {
            throw LCompilers::CodeGenError("Unsupported type-spec for unlimited polymorphic array allocation");
        }

        // Step 1: ONE class wrapper, stored in array_data_ptr after Step 2
        int64_t class_wrapper_size = llvm::DataLayout(module->getDataLayout()).getTypeAllocSize(llvm_class_type);
        auto allocate_class_wrapper = [&]() -> llvm::Value* {
            llvm::Value* wrapper_mem = LLVM::lfortran_malloc(context, *module, *builder,
                llvm::ConstantInt::get(context, llvm::APInt(64, class_wrapper_size)));
            builder->CreateMemSet(wrapper_mem, llvm::ConstantInt::get(context, llvm::APInt(8, 0)),
                class_wrapper_size, llvm::MaybeAlign());
            return builder->CreateBitCast(wrapper_mem, llvm_class_type->getPointerTo());
        };
        llvm::Value* class_wrapper = nullptr;
        if (realloc) {
            class_wrapper = allocate_class_wrapper();
        }

        // Step 2: Allocate the data array with the intrinsic element type
        uint64_t element_size = llvm::DataLayout(module->getDataLayout()).getTypeAllocSize(llvm_element_type);
        llvm::Value* total_bytes = builder->CreateMul(
            llvm_utils->convert_kind(size, llvm::Type::getInt64Ty(context)),
            llvm::ConstantInt::get(context, llvm::APInt(64, element_size)));
        llvm::Value* data_mem = nullptr;
        if (realloc) {
            // For realloc, load existing data pointer from wrapper's data field
            // For realloc, load existing data pointer from wrapper's data field
            llvm::Value* existing_data_ptr = llvm_utils->CreateGEP2(llvm_class_type, class_wrapper, 1);
            llvm::Value* existing_data = builder->CreateLoad(llvm_utils->i8_ptr, existing_data_ptr);
            data_mem = LLVM::lfortran_realloc(context, *module, *builder, existing_data, total_bytes);
        } else {
            data_mem = LLVM::lfortran_malloc(context, *module, *builder, total_bytes);
        }
        // The wrapper is allocated and stored once the data is allocated, so
        // that a failed allocation leaves the array unallocated.
        llvm_utils->check_allocation(data_mem, total_bytes);
        if (!realloc) {
            class_wrapper = allocate_class_wrapper();
        }
        builder->CreateStore(class_wrapper, array_data_ptr);
        builder->CreateMemSet(data_mem, llvm::ConstantInt::get(context, llvm::APInt(8, 0)),
            total_bytes, llvm::MaybeAlign());

        // Step 2b: For string types, initialize each string descriptor
        if (is_string_type && string_len) {
            llvm::Value* str_len_i64 = llvm_utils->convert_kind(
                string_len, llvm::Type::getInt64Ty(context));
            llvm::Value* num_elements = llvm_utils->convert_kind(
                size, llvm::Type::getInt64Ty(context));
            llvm_utils->init_string_descriptors(data_mem, num_elements, str_len_i64);
        }

        // Step 3: Store data pointer in wrapper
        // wrapper is {vptr_type, i8*}, data goes in field 1
        llvm::Value* data_field = llvm_utils->CreateGEP2(llvm_class_type, class_wrapper, 1);
        builder->CreateStore(data_mem, data_field);
        // Store vptr for the element type
        store_intrinsic_type_vptr(alloc_type, kind, class_wrapper, module);
    }

    void LLVMStruct::store_intrinsic_type_vptr(ASR::ttype_t* ttype, int kind, llvm::Value* ptr, llvm::Module* module)
    {
        ttype = ASRUtils::type_get_past_allocatable_pointer(ttype);
        kind = ASRUtils::extract_kind_from_ttype_t(ttype);
        if (intrinsic_type_vtab.find(ASRUtils::intrinsic_type_to_str_with_kind(
                ttype, ASRUtils::extract_kind_from_ttype_t(ttype))) == intrinsic_type_vtab.end()) {
            create_vtab_for_intrinsic_type(ttype,
                ASRUtils::extract_kind_from_ttype_t(ttype), module);
        }
        llvm::Value* v_ptr = builder->CreateBitCast(ptr, llvm_utils->vptr_type->getPointerTo());
        llvm::Constant* vtable = intrinsic_type_vtab.at(ASRUtils::intrinsic_type_to_str_with_kind(ttype, kind));
        llvm::Type* vtab_type = intrinsic_type_vtabtype.at(ASRUtils::intrinsic_type_to_str_with_kind(ttype, kind));
        llvm::Value* zero = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 0);
        llvm::Value* two = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 2);

        llvm::Constant* gep = llvm::ConstantExpr::getInBoundsGetElementPtr(vtab_type,
            vtable, { zero, zero, two });
        gep = llvm::ConstantExpr::getBitCast(gep, llvm_utils->vptr_type);
        builder->CreateStore(gep, v_ptr);
    }

    llvm::Constant* LLVMStruct::get_intrinsic_type_vptr(ASR::ttype_t* ttype, int kind, llvm::Module* module)
    {
        ttype = ASRUtils::type_get_past_allocatable_pointer(ttype);
        kind = ASRUtils::extract_kind_from_ttype_t(ttype);
        std::string key = ASRUtils::intrinsic_type_to_str_with_kind(ttype, kind);
        if (intrinsic_type_vtab.find(key) == intrinsic_type_vtab.end()) {
            create_vtab_for_intrinsic_type(ttype, kind, module);
        }
        llvm::Constant* vtable = intrinsic_type_vtab.at(key);
        llvm::Type* vtab_type = intrinsic_type_vtabtype.at(key);
        llvm::Value* zero = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 0);
        llvm::Value* two = llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), 2);
        llvm::Constant* gep = llvm::ConstantExpr::getInBoundsGetElementPtr(vtab_type,
            vtable, { zero, zero, two });
        gep = llvm::ConstantExpr::getBitCast(gep, llvm_utils->vptr_type);
        return gep;
    }

    void LLVMStruct::collect_vtable_function_impls(ASR::symbol_t *struct_sym, 
        std::vector<llvm::Constant*>& impls, llvm::Module* module)
    {
        struct_sym = ASRUtils::symbol_get_past_external(struct_sym);
        ASR::Struct_t* struct_t = ASR::down_cast<ASR::Struct_t>(struct_sym);

        if (struct_t->m_parent) {
            collect_vtable_function_impls(struct_t->m_parent, impls, module);
        }
        for (auto &item : struct_t->m_symtab->get_scope()) {
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(item.second);
            if (ASR::is_a<ASR::StructMethodDeclaration_t>(*sym)) {
                ASR::StructMethodDeclaration_t* method_decl = ASR::down_cast<ASR::StructMethodDeclaration_t>(sym);
                ASR::symbol_t* impl_sym = ASRUtils::symbol_get_past_external(method_decl->m_proc);
                // The ancestor whose slot this binding takes over: the owner
                // of the binding it overrides. A binding named like an
                // inaccessible private one of an ancestor overrides nothing
                // and gets a slot of its own.
                ASR::symbol_t* par = nullptr;
                if (struct_t->m_parent) {
                    par = ASRUtils::symbol_get_past_external(struct_t->m_parent);
                    if (method_decl->m_parent_symtab == struct_t->m_symtab) {
                        ASR::StructMethodDeclaration_t* base =
                            ASRUtils::overridden_binding(*method_decl);
                        par = base ? ASRUtils::symbol_get_past_external(
                            ASR::down_cast<ASR::symbol_t>(base->m_parent_symtab->asr_owner))
                            : nullptr;
                    }
                }
                int64_t parent_offset = -1;
                if (par) {
                    auto par_offsets = struct_vtab_function_offset.find(par);
                    if (par_offsets != struct_vtab_function_offset.end()) {
                        auto par_offset = par_offsets->second.find(method_decl->m_name);
                        if (par_offset != par_offsets->second.end()) {
                            parent_offset = par_offset->second;
                        }
                    }
                }
                if (method_decl->m_is_deferred) {
                    // Case: a deferred binding overriding a deferred binding of the parent
                    // keeps the parent's slot, so overrides in extensions land in that slot
                    if (parent_offset >= 0) {
                        struct_vtab_function_offset[struct_sym][method_decl->m_name] = parent_offset;
                        continue;
                    }
                    llvm::FunctionType *func_type = llvm_utils->get_function_type(
                        *(ASR::down_cast<ASR::Function_t>(
                            ASRUtils::symbol_get_past_external(method_decl->m_proc))),
                        module);
                    struct_vtab_function_offset[struct_sym][method_decl->m_name] = impls.size() - 2;
                    impls.push_back(llvm::ConstantPointerNull::get(llvm::PointerType::getUnqual(func_type)));
                } else {
                    uint64_t h = get_hash((ASR::asr_t*)impl_sym);
                    if (llvm_symtab_fn.find(h) == llvm_symtab_fn.end()) {
                        // Eg. `call_subroutine_without_type_01.f90`
                        llvm::FunctionType* fntype = llvm_utils->get_function_type(
                            *ASR::down_cast<ASR::Function_t>(impl_sym), module);
                        llvm::Function* fn = llvm::Function::Create(fntype,
                            llvm::Function::ExternalLinkage, ASRUtils::symbol_name(impl_sym), module);
                        llvm_symtab_fn[h] = fn;
                    }
                    llvm::Function* F = llvm_symtab_fn[h];
                    // Case: If current method is overriding a method of an
                    // ancestor class, it takes over that method's slot.
                    if (parent_offset >= 0) {
                        impls[parent_offset + 2] = llvm::ConstantExpr::getBitCast(F, llvm_utils->i8_ptr);
                        struct_vtab_function_offset[struct_sym][method_decl->m_name] = parent_offset;
                        continue;
                    }
                    struct_vtab_function_offset[struct_sym][method_decl->m_name] = impls.size() - 2;  // -2 to account for reserved null ptr and type info
                    impls.push_back(llvm::ConstantExpr::getBitCast(F, llvm_utils->i8_ptr));
                }
            }
        }

        // Inherit index of not-overriden methods from parent class
        if (struct_t->m_parent && 
                struct_vtab_function_offset.find(
                    ASRUtils::symbol_get_past_external(struct_t->m_parent)) != struct_vtab_function_offset.end()) {
            for(auto &item: struct_vtab_function_offset[ASRUtils::symbol_get_past_external(struct_t->m_parent)]) {
                if (struct_vtab_function_offset[struct_sym].find(item.first) == 
                        struct_vtab_function_offset[struct_sym].end()) {
                    struct_vtab_function_offset[struct_sym][item.first] = item.second;
                }
            }
        }
    }

    int64_t LLVMStruct::get_vtable_function_offset(ASR::symbol_t* struct_sym,
        ASR::StructMethodDeclaration_t* binding)
    {
        std::string name = binding->m_name;
        if (binding->m_parent_symtab != nullptr &&
                binding->m_parent_symtab->asr_owner != nullptr &&
                ASR::is_a<ASR::symbol_t>(*binding->m_parent_symtab->asr_owner)) {
            ASR::symbol_t* owner = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::symbol_t>(binding->m_parent_symtab->asr_owner));
            auto it = struct_vtab_function_offset.find(owner);
            if (it != struct_vtab_function_offset.end() &&
                    it->second.find(name) != it->second.end()) {
                return it->second[name];
            }
        }
        return struct_vtab_function_offset[struct_sym][name];
    }

    // Program-wide unique name of a derived type: its owners from the
    // outermost scope to the type, joined by `.` (which no Fortran name
    // contains). The vtable and type-info globals are `linkonce_odr`, so
    // distinct types of equal name in different modules must not share a name.
    static std::string qualified_struct_name(ASR::symbol_t* struct_sym) {
        struct_sym = ASRUtils::symbol_get_past_external(struct_sym);
        std::string name = ASRUtils::symbol_name(struct_sym);
        for (ASR::symbol_t* owner = ASRUtils::get_asr_owner(struct_sym); owner;
                owner = ASRUtils::get_asr_owner(owner)) {
            std::string owner_name = ASR::is_a<ASR::Module_t>(*owner)
                ? ASRUtils::mangle_module_name(ASRUtils::symbol_name(owner))
                : std::string(ASRUtils::symbol_name(owner));
            name = owner_name + "." + name;
        }
        return name;
    }

    void LLVMStruct::create_type_info_for_intrinsic_type(ASR::ttype_t* ttype, int kind, llvm::Module* module)
    {
        if (intrinsic_type_info.find(ASRUtils::intrinsic_type_to_str_with_kind(ttype, kind))
            != intrinsic_type_info.end()) {
            return;
        }

        const std::string type_info_name = "_Type_Info_" + ASRUtils::intrinsic_type_to_str_with_kind(ttype, kind);

        std::vector<llvm::Type*> type_info_member_types = {
            llvm_utils->i8_ptr,
            llvm_utils->i8_ptr,
            llvm_utils->i8_ptr,
            llvm_utils->i8_ptr
        };
        std::vector<llvm::Constant*> type_info_member_values;
        type_info_member_values.reserve(4); // A type-info object has 4 members.

        // Intrinsic type ttype number + kind (used as a unique tag)
        type_info_member_values.push_back(llvm::ConstantExpr::getIntToPtr(
            llvm::ConstantInt::get(llvm::Type::getInt32Ty(context), (int) ttype->type + kind),
            llvm_utils->i8_ptr));

        ASR::ttype_t* extracted = ASRUtils::extract_type(ttype);
        llvm::Type* llvm_type = ASRUtils::is_character(*extracted)
            ? llvm_utils->string_descriptor
            : llvm_utils->get_type_from_ttype_t_util(nullptr, ttype, module);
        uint64_t type_size = llvm::DataLayout(module->getDataLayout()).getTypeAllocSize(llvm_type);
        type_info_member_values.push_back(
            llvm::ConstantExpr::getIntToPtr(
                llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), type_size),
                llvm_utils->i8_ptr));
        // No parent for intrinsic types
        type_info_member_values.push_back(llvm::ConstantPointerNull::get(llvm_utils->i8_ptr));
        // No type family: the type is its own family
        type_info_member_values.push_back(llvm::ConstantPointerNull::get(llvm_utils->i8_ptr));

        llvm::StructType* type_info_struct_type = llvm::StructType::get(context, type_info_member_types, false);
        
        llvm::Constant* type_info_init = llvm::ConstantStruct::get(
            type_info_struct_type, type_info_member_values);

        llvm::GlobalVariable* type_info_var = new llvm::GlobalVariable(*module,
                                                            type_info_struct_type,
                                                            true,
                                                            llvm::GlobalValue::LinkOnceODRLinkage,
                                                            type_info_init,
                                                            type_info_name);
        // Metadata addresses are nominal identities used by SELECT TYPE.
        type_info_var->setAlignment(llvm::MaybeAlign(8));

        intrinsic_type_info.insert(
            std::make_pair(ASRUtils::intrinsic_type_to_str_with_kind(ttype, kind), type_info_var));
    }

    void LLVMStruct::create_vtab_for_intrinsic_type(ASR::ttype_t* ttype, int kind, llvm::Module* module)
    {
        // Unlimited polymorphic character values always use DescriptorString
        // storage in their shared vtable, type-info, copy, allocate, and
        // finalize helpers, even when vtable creation is first triggered by a
        // CChar string (e.g. from StringArraySinglePointer).
        ASR::String_t normalized_str;
        ASR::ttype_t* extracted = ASRUtils::extract_type(ttype);
        if (ASR::is_a<ASR::String_t>(*extracted) &&
                ASR::down_cast<ASR::String_t>(extracted)->m_physical_type !=
                    ASR::string_physical_typeType::DescriptorString) {
            normalized_str = *ASR::down_cast<ASR::String_t>(extracted);
            normalized_str.m_physical_type = ASR::string_physical_typeType::DescriptorString;
            ttype = &normalized_str.base;
        }

        create_type_info_for_intrinsic_type(ttype, kind, module);

        std::vector<llvm::Constant*> slots;
        llvm::Function* copy_function = define_intrinsic_type_copy_function(ttype, module);
        llvm::Function* allocate_function = define_intrinsic_type_allocate_function(ttype, module);
        llvm::Function* finalize_function = finalizer_instnace.get_UPoly_finalize_fn(ttype, nullptr, true);
        llvm::Function* free_function = finalizer_instnace.get_UPoly_finalize_fn(ttype, nullptr, false);
        std::string value_copy_name = "_value" + copy_function->getName().str();
        llvm::Function* value_copy_function = module->getFunction(value_copy_name);
        if (!value_copy_function) {
            value_copy_function = llvm::Function::Create(
                llvm_utils->struct_value_copy_functype,
                llvm::GlobalValue::LinkOnceODRLinkage,
                value_copy_name, module);
            auto saved_ip = builder->saveIP();
            builder->SetInsertPoint(llvm::BasicBlock::Create(context, "entry", value_copy_function));
            std::vector<llvm::Value*> value_copy_args;
            for (llvm::Argument& arg : value_copy_function->args()) {
                value_copy_args.push_back(&arg);
            }
            llvm_utils->create_if_else(builder->CreateIsNotNull(value_copy_args[0]), [&]() {
                builder->CreateCall(copy_function, {value_copy_args[0], value_copy_args[1],
                    value_copy_args[4]});
            }, [](){});
            builder->CreateRetVoid();
            builder->restoreIP(saved_ip);
        }
        slots.push_back(llvm::ConstantExpr::getBitCast(value_copy_function, llvm_utils->i8_ptr)); // Value copy (vptr[-2])
        slots.push_back(llvm::ConstantExpr::getBitCast(intrinsic_type_info.at(
            ASRUtils::intrinsic_type_to_str_with_kind(ttype, kind)), llvm_utils->i8_ptr));  // Type Info
        slots.push_back(llvm::ConstantExpr::getBitCast(copy_function, llvm_utils->i8_ptr));
        slots.push_back(llvm::ConstantExpr::getBitCast(allocate_function, llvm_utils->i8_ptr));
        LCOMPILERS_ASSERT(static_cast<int>(slots.size()) - 2 == LLVMFinalize::vtable_finalize_slot)
        slots.push_back(llvm::ConstantExpr::getBitCast(finalize_function, llvm_utils->i8_ptr));
        LCOMPILERS_ASSERT(static_cast<int>(slots.size()) - 2 == LLVMFinalize::vtable_free_slot)
        slots.push_back(llvm::ConstantExpr::getBitCast(free_function, llvm_utils->i8_ptr));

        llvm::ArrayType *arrTy = llvm::ArrayType::get(llvm_utils->i8_ptr, slots.size());
        llvm::Constant *arrInit = llvm::ConstantArray::get(arrTy, slots);
        std::string gv_name = "_VTable_" + ASRUtils::intrinsic_type_to_str_with_kind(ttype, kind);
        llvm::StructType *outerStructTy = llvm::StructType::get(context, { arrTy }, false);
        llvm::Constant *structInit = llvm::ConstantStruct::get(outerStructTy, arrInit);

        llvm::GlobalVariable *gv = new llvm::GlobalVariable(*module, 
            outerStructTy, true, llvm::GlobalValue::LinkOnceODRLinkage,
            structInit, gv_name);
        gv->setUnnamedAddr(llvm::GlobalValue::UnnamedAddr::Global); // unnamed_addr
        gv->setAlignment(llvm::MaybeAlign(8));
        intrinsic_type_vtab.insert(
            std::make_pair(ASRUtils::intrinsic_type_to_str_with_kind(ttype, kind), gv));
        intrinsic_type_vtabtype.insert(
            std::make_pair(ASRUtils::intrinsic_type_to_str_with_kind(ttype, kind), outerStructTy));
        fill_intrinsic_type_copy_body(ttype, copy_function, module);
        fill_intrinsic_type_allocate_body(ttype, allocate_function, module);
    }

    static bool struct_may_use_defined_assignment(ASR::Struct_t* st) {
        if (st->m_parent != nullptr) {
            return true;
        }
        for (size_t i = 0; i < st->n_members; i++) {
            ASR::symbol_t* m = st->m_symtab->get_symbol(st->m_members[i]);
            if (m && ASR::is_a<ASR::Variable_t>(*m)) {
                ASR::ttype_t* mtype = ASRUtils::symbol_type(m);
                if (!ASRUtils::is_pointer(mtype) &&
                        ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(mtype))) {
                    return true;
                }
            }
        }
        return false;
    }

    void LLVMStruct::create_new_vtable_for_struct_type(ASR::symbol_t* struct_sym, llvm::Module* module)
    {
        struct_sym = ASRUtils::symbol_get_past_external(struct_sym);
        if (newclass2vtab.find(struct_sym) != newclass2vtab.end()
            || ASRUtils::is_unlimited_polymorphic_type(struct_sym)) {
            return ;
        }

        ASR::Struct_t* struct_t = ASR::down_cast<ASR::Struct_t>(struct_sym);
        if (struct_t->m_parent != nullptr) {
            // First create VTable for parent
            create_new_vtable_for_struct_type(ASRUtils::symbol_get_past_external(
                struct_t->m_parent), module);
        }

        create_type_info_for_struct(struct_sym, module);

        std::string gv_name = "_VTable_" + qualified_struct_name(struct_sym);
        if (llvm::GlobalVariable *existing = module->getNamedGlobal(gv_name)) {
            newclass2vtab[struct_sym] = existing;
            newclass2vtabtype[struct_sym] = llvm::cast<llvm::StructType>(existing->getValueType());
            for (const auto &entry : newclass2vtab) {
                if (entry.first != struct_sym && entry.second == existing) {
                    if (newclass2copyfn.count(entry.first)) {
                        newclass2copyfn[struct_sym] = newclass2copyfn[entry.first];
                    }
                    if (newclass2valuecopyfn.count(entry.first)) {
                        newclass2valuecopyfn[struct_sym] = newclass2valuecopyfn[entry.first];
                    }
                    if (struct_vtab_function_offset.count(entry.first)) {
                        struct_vtab_function_offset[struct_sym] =
                            struct_vtab_function_offset[entry.first];
                    }
                    break;
                }
            }
            return;
        }

        llvm::Type *i8Ty = llvm::Type::getInt8Ty(context);
        llvm::PointerType *i8PtrTy = llvm::PointerType::get(i8Ty, 0);

        std::vector<llvm::Constant*> slots;
        // create and add copy functions
        llvm::Function* copy_function = define_struct_copy_function(struct_sym, module, false);
        newclass2copyfn[struct_sym] = copy_function;
        llvm::Function* value_copy_function = define_struct_copy_function(struct_sym, module, true);
        newclass2valuecopyfn[struct_sym] = value_copy_function;
        slots.push_back(llvm::ConstantExpr::getBitCast(
            value_copy_function, i8PtrTy));                                     // Value copy (vptr[-2])
        slots.push_back(llvm::ConstantExpr::getBitCast(
            newclass2typeinfo.at(struct_sym), llvm_utils->i8_ptr));             // Type Info
        // std::cout<<"Getting pointer to method for struct: "<<ASRUtils::symbol_name(struct_sym)<<std::endl;
        llvm::Function* allocate_array_members_function = define_allocate_struct_function(struct_sym, module);
        llvm::Function* finalize_function = finalizer_instnace.get_UPoly_finalize_fn(struct_t, true);
        llvm::Function* free_function = finalizer_instnace.get_UPoly_finalize_fn(struct_t, false);
        struct_vtab_function_offset[struct_sym]["_lfortran_struct_copy"] = slots.size() - 2;
        slots.push_back(llvm::ConstantExpr::getBitCast(copy_function, llvm_utils->i8_ptr));
        struct_vtab_function_offset[struct_sym]["_lfortran_allocate_struct_array_members"] = slots.size() - 2;
        slots.push_back(llvm::ConstantExpr::getBitCast(allocate_array_members_function, llvm_utils->i8_ptr));
        LCOMPILERS_ASSERT(static_cast<int>(slots.size()) - 2 == LLVMFinalize::vtable_finalize_slot)
        slots.push_back(llvm::ConstantExpr::getBitCast(finalize_function, llvm_utils->i8_ptr));
        LCOMPILERS_ASSERT(static_cast<int>(slots.size()) - 2 == LLVMFinalize::vtable_free_slot)
        slots.push_back(llvm::ConstantExpr::getBitCast(free_function, llvm_utils->i8_ptr));
        collect_vtable_function_impls(struct_sym, slots, module);

        llvm::ArrayType *arrTy = llvm::ArrayType::get(i8PtrTy, slots.size());
        llvm::Constant *arrInit = llvm::ConstantArray::get(arrTy, slots);
        llvm::StructType *outerStructTy = llvm::StructType::get(context, { arrTy }, false);
        llvm::Constant *structInit = llvm::ConstantStruct::get(outerStructTy, arrInit);

        llvm::GlobalVariable *gv = new llvm::GlobalVariable(*module, 
            outerStructTy, true, llvm::GlobalValue::LinkOnceODRLinkage,
            structInit, gv_name);
        gv->setUnnamedAddr(llvm::GlobalValue::UnnamedAddr::Global); // unnamed_addr
        gv->setAlignment(llvm::MaybeAlign(8));
        newclass2vtab[struct_sym] = gv;
        newclass2vtabtype[struct_sym] = outerStructTy;
        // populate copy function body after creating vtable
        fill_struct_copy_body(struct_sym, copy_function, module, false);
        fill_struct_copy_body(struct_sym, value_copy_function, module, true);
        fill_allocate_struct_body(struct_sym, allocate_array_members_function, module);
    }

    llvm::Constant* LLVMStruct::get_type_family(ASR::Struct_t* struct_t, llvm::Module* module)
    {
        ASR::Struct_t* kind_template = ASRUtils::get_kind_template(struct_t);
        bool has_kind_params = false;
        for (ASR::Struct_t* t = kind_template; t && !has_kind_params;
                t = ASRUtils::get_struct_parent(t)) {
            has_kind_params = t->n_kind_params > 0;
        }
        if (!has_kind_params) {
            return llvm::ConstantPointerNull::get(llvm_utils->i8_ptr);
        }
        // Only the address of the family object is used. It is writable, so
        // that it is never merged with another one.
        const std::string family_name = "_Type_Family_"
            + qualified_struct_name(&kind_template->base);
        llvm::GlobalVariable* family = module->getNamedGlobal(family_name);
        if (family == nullptr) {
            family = new llvm::GlobalVariable(*module,
                llvm::Type::getInt8Ty(context), false,
                llvm::GlobalValue::LinkOnceODRLinkage,
                llvm::ConstantInt::get(llvm::Type::getInt8Ty(context), 0),
                family_name);
        }
        return llvm::ConstantExpr::getBitCast(family, llvm_utils->i8_ptr);
    }

    void LLVMStruct::create_type_info_for_struct(ASR::symbol_t* struct_sym, llvm::Module* module)
    {
        if (newclass2typeinfo.find(struct_sym) != newclass2typeinfo.end()) return;

        LCOMPILERS_ASSERT_MSG(
            ASR::is_a<ASR::Struct_t>(*ASRUtils::symbol_get_past_external(struct_sym)),
            "Expect `ASR::Struct_t`, got " + ASRUtils::symbol_to_str_fortran(*struct_sym, true));


        ASR::Struct_t* struct_t = ASR::down_cast<ASR::Struct_t>(ASRUtils::symbol_get_past_external(struct_sym));
        const std::string type_info_name = "_Type_Info_" + qualified_struct_name(struct_sym);
        if (llvm::GlobalVariable *existing = module->getNamedGlobal(type_info_name)) {
            newclass2typeinfo.insert(
                std::pair(ASRUtils::symbol_get_past_external(struct_sym), existing));
            return;
        }

        std::vector<llvm::Type*> type_info_member_types = {
            llvm_utils->i8_ptr,
            llvm_utils->i8_ptr,
            llvm_utils->i8_ptr,
            llvm_utils->i8_ptr
        };
        std::vector<llvm::Constant*> type_info_member_values;
        type_info_member_values.reserve(4); // A type-info object has 4 members.

        if (struct_t->m_parent) {
            create_type_info_for_struct(struct_t->m_parent, module);
        }

        // Struct name
        type_info_member_values.push_back(llvm::ConstantExpr::getBitCast(
            LCompilers::create_global_string_ptr(context, *module, *builder, std::string(struct_t->m_name),
                                           "_Name_" + std::string(struct_t->m_name)),
            llvm_utils->i8_ptr));
        llvm::Type* struct_type = llvm_utils->getStructType(struct_t, module, false);
        uint64_t struct_size = llvm::DataLayout(module->getDataLayout()).getTypeAllocSize(struct_type);
        type_info_member_values.push_back(
            llvm::ConstantExpr::getIntToPtr(
                llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), struct_size),
                llvm_utils->i8_ptr));
        if (struct_t->m_parent) {
            // Pointer to parent struct's type-info
            type_info_member_values.push_back(llvm::ConstantExpr::getBitCast(
                newclass2typeinfo.at(ASRUtils::symbol_get_past_external(struct_t->m_parent)), llvm_utils->i8_ptr));
        } else {
            // No parent — null pointer
            type_info_member_values.push_back(llvm::ConstantPointerNull::get(llvm_utils->i8_ptr));
        }
        // The type family: the specializations of a type with kind type
        // parameters share one, which SAME_TYPE_AS and EXTENDS_TYPE_OF
        // compare, as they do not consider kind type parameters. Any other
        // type is its own family (null).
        type_info_member_values.push_back(get_type_family(struct_t, module));

        llvm::StructType* type_info_struct_type = llvm::StructType::get(context, type_info_member_types, false);
        
        llvm::Constant* type_info_init = llvm::ConstantStruct::get(
            type_info_struct_type, type_info_member_values);

        llvm::GlobalVariable* type_info_var = new llvm::GlobalVariable(*module,
                                                            type_info_struct_type,
                                                            true,
                                                            llvm::GlobalValue::LinkOnceODRLinkage,
                                                            type_info_init,
                                                            type_info_name);
        // Metadata addresses are nominal identities used by SELECT TYPE.
        type_info_var->setAlignment(llvm::MaybeAlign(8));

        newclass2typeinfo.insert(
            std::pair(ASRUtils::symbol_get_past_external(struct_sym), type_info_var));
    }

    // Creates a function that every translation unit that uses the type
    // `struct_sym` defines, such as the one that copies an object of it. These
    // can take most of the code of a program, so for a type of a module the
    // linker keeps one of the identical definitions, which a name that is
    // unique program-wide allows. The owner of any other type may be local to
    // a translation unit (a procedure, a BLOCK or a submodule), and so is its
    // function. A later interactive cell may define the module again.
    llvm::Function* LLVMStruct::create_function_of_type(const std::string& prefix,
            ASR::symbol_t* struct_sym, llvm::FunctionType* type, llvm::Module* module)
    {
        const std::string name = prefix + qualified_struct_name(struct_sym);
        ASR::symbol_t* owner = ASRUtils::get_asr_owner(
            ASRUtils::symbol_get_past_external(struct_sym));
        if (llvm_utils->compiler_options.interactive || !owner ||
                !ASR::is_a<ASR::Module_t>(*owner) ||
                ASR::down_cast<ASR::Module_t>(owner)->m_parent_module != nullptr ||
                module->getFunction(name) != nullptr) {
            return llvm::Function::Create(type, llvm::Function::InternalLinkage,
                name, module);
        }
        llvm::Function* func = llvm::Function::Create(type,
            llvm::Function::LinkOnceODRLinkage, name, module);
        func->setVisibility(llvm::GlobalValue::HiddenVisibility);
        // The target triple of `module` is set only after code generation
        if (llvm_utils->odr_definitions_use_comdat) {
            func->setComdat(module->getOrInsertComdat(name));
        }
        return func;
    }

    llvm::Function* LLVMStruct::define_allocate_struct_function(ASR::symbol_t* struct_sym, llvm::Module* module) 
    {
        llvm::FunctionType *funcType = llvm::FunctionType::get(
            llvm::Type::getVoidTy(context),
            {llvm_utils->i8_ptr->getPointerTo()},
            false
        );

        return create_function_of_type("_allocate_struct_", struct_sym, funcType, module);
    }

    void LLVMStruct::fill_allocate_struct_body(
        ASR::symbol_t* struct_sym, llvm::Function* func, llvm::Module* module) 
    {
        Allocator al(1024);
        llvm::BasicBlock *savedBB = builder->GetInsertBlock();
        llvm::BasicBlock *entry = llvm::BasicBlock::Create(context, "entry", func);
        builder->SetInsertPoint(entry);

        // Get function arguments
        std::vector<llvm::Value*> argsVec;
        for (llvm::Argument &arg : func->args()) {
            argsVec.push_back(&arg);
        }

        ASR::Struct_t* struct_t = ASR::down_cast<ASR::Struct_t>(
            ASRUtils::symbol_get_past_external(struct_sym));

        llvm::Type *class_type = llvm_utils->getClassType(struct_t, false);
        llvm::Type *struct_type = llvm_utils->getStructType(struct_t, module);

        // allocate class wrapper first
        llvm::DataLayout data_layout(module->getDataLayout());
        int64_t type_size = data_layout.getTypeAllocSize(class_type);
        llvm::Value* malloc_size = llvm::ConstantInt::get(
            llvm_utils->getIntType(4), llvm::APInt(32, type_size));
        llvm::Value* malloc_ptr = LLVMArrUtils::lfortran_malloc(
            context, *module, *builder, malloc_size);
        builder->CreateMemSet(malloc_ptr, llvm::ConstantInt::get(
            context, llvm::APInt(8, 0)), malloc_size, llvm::MaybeAlign());
        builder->CreateStore(malloc_ptr, argsVec[0]);
        
        // Store VPtr
        llvm::Value* actual_ptr = llvm_utils->CreateLoad2(llvm_utils->i8_ptr, argsVec[0]);
        actual_ptr = builder->CreateBitCast(actual_ptr, class_type->getPointerTo());
        store_class_vptr(struct_sym, actual_ptr, module);

        // allocate struct object
        actual_ptr = llvm_utils->create_gep2(class_type, actual_ptr, 1);
        type_size = data_layout.getTypeAllocSize(struct_type);
        int64_t alloc_size = type_size ? type_size : 1;
        malloc_size = llvm::ConstantInt::get(
            llvm_utils->getIntType(4), llvm::APInt(32, alloc_size));
        malloc_ptr = LLVMArrUtils::lfortran_malloc(
            context, *module, *builder, malloc_size);
        builder->CreateMemSet(malloc_ptr, llvm::ConstantInt::get(
            context, llvm::APInt(8, 0)), malloc_size, llvm::MaybeAlign());
        malloc_ptr = builder->CreateBitCast(malloc_ptr, struct_type->getPointerTo());
        builder->CreateStore(malloc_ptr, actual_ptr);
        ASR::ttype_t* struct_signature = ASRUtils::make_StructType_t_util(
            al, struct_sym->base.loc, struct_sym, true);
        allocate_struct_array_members(struct_t, malloc_ptr, struct_signature, false);
        builder->CreateRetVoid();

        if (savedBB) {
            builder->SetInsertPoint(savedBB, savedBB->end());
        }
    }

    llvm::Function* LLVMStruct::define_struct_copy_function(ASR::symbol_t* struct_sym,
            llvm::Module* module, bool value_copy)
    {
        llvm::FunctionType *funcType = value_copy
            ? llvm_utils->struct_value_copy_functype
            : llvm_utils->struct_copy_functype;

        return create_function_of_type(value_copy ? "_value_copy_" : "_copy_",
            struct_sym, funcType, module);
    }

    void LLVMStruct::fill_struct_copy_body(ASR::symbol_t* struct_sym, llvm::Function* func,
            llvm::Module* module, bool value_copy)
    {
        Allocator al(1024);
        llvm::BasicBlock *savedBB = builder->GetInsertBlock();
        llvm::BasicBlock *entry = llvm::BasicBlock::Create(context, "entry", func);
        builder->SetInsertPoint(entry);

        // Get function arguments
        std::vector<llvm::Value*> argsVec;
        for (llvm::Argument &arg : func->args()) {
            argsVec.push_back(&arg);
        }
        ASR::Struct_t* struct_t = ASR::down_cast<ASR::Struct_t>(
            ASRUtils::symbol_get_past_external(struct_sym));
        llvm::Type *struct_type = llvm_utils->get_type_from_ttype_t_util(
            ASRUtils::symbol_type(struct_sym), struct_sym, module);
        llvm::Value *src = builder->CreateBitCast(argsVec[0], struct_type->getPointerTo());
        llvm::Value *dst = builder->CreateBitCast(argsVec[1], struct_type->getPointerTo());
        auto copy = [&](bool defined_components, llvm::Value* finalize_dest) {
            llvm_utils->deepcopy(ASRUtils::EXPR(ASR::make_Var_t(al,
                struct_sym->base.loc, struct_sym)), src, dst,
                ASRUtils::symbol_type(struct_sym), ASRUtils::symbol_type(struct_sym),
                module, defined_components, finalize_dest);
        };
        if (value_copy) {
            llvm_utils->create_if_else(argsVec[2], [&]() {
                allocate_struct_members(struct_t, dst, ASRUtils::symbol_type(struct_sym));
            }, [](){});
            llvm_utils->create_if_else(builder->CreateIsNotNull(argsVec[0]), [&]() {
                if (struct_may_use_defined_assignment(struct_t)) {
                    llvm_utils->create_if_else(argsVec[3], [&]() { copy(true, argsVec[4]); },
                        [&]() { copy(false, argsVec[4]); });
                } else {
                    copy(false, argsVec[4]);
                }
            }, [](){});
        } else {
            // A destination that has just been allocated is defined by the copy,
            // and not finalized (F2018 7.5.6.3 p1).
            copy(false, argsVec[2]);
        }
        builder->CreateRetVoid();

        if (savedBB) {
            builder->SetInsertPoint(savedBB, savedBB->end());
        }
    }

    llvm::Function* LLVMStruct::define_intrinsic_type_copy_function(ASR::ttype_t* type, llvm::Module* module) 
    {
        llvm::FunctionType *funcType = llvm_utils->struct_copy_functype;

        // Create the function in the module
        std::string func_name = "_copy_" + ASRUtils::intrinsic_type_to_str_with_kind(
            type, ASRUtils::extract_kind_from_ttype_t(type));
        if (llvm::Function *existing = module->getFunction(func_name)) {
            return existing;
        }
        llvm::Function *func = llvm::Function::Create(
            funcType,
            llvm::Function::LinkOnceODRLinkage,
            func_name,
            module
        );
        return func;
    }

    void LLVMStruct::fill_intrinsic_type_copy_body(ASR::ttype_t* type, llvm::Function* func, llvm::Module* module) 
    {    
        Allocator al(1024);
        llvm::BasicBlock *savedBB = builder->GetInsertBlock();
        llvm::BasicBlock *entry = llvm::BasicBlock::Create(context, "entry", func);
        builder->SetInsertPoint(entry);

        // Get function arguments
        std::vector<llvm::Value*> argsVec;
        for (llvm::Argument &arg : func->args()) {
            argsVec.push_back(&arg);
        }
        type = ASRUtils::extract_type(type);
        llvm::Type *llvm_type = ASRUtils::is_character(*type)
            ? llvm_utils->string_descriptor
            : llvm_utils->get_type_from_ttype_t_util(type, nullptr, module);
        llvm::Value *src = builder->CreateBitCast(argsVec[0], llvm_type->getPointerTo());
        llvm::Value *dst = builder->CreateBitCast(argsVec[1], llvm_type->getPointerTo());
        if (ASRUtils::is_character(*type)) {
            // The destination string descriptor is freshly allocated and zeroed
            // by the VTable allocate function, so its data pointer is NULL.
            // Use deferred+allocatable flags so _lfortran_strcpy allocates the
            // destination buffer instead of asserting it is non-NULL.
            llvm::Value* lhs_data = llvm_utils->create_gep2(llvm_type, dst, 0);
            llvm::Value* lhs_len = llvm_utils->create_gep2(llvm_type, dst, 1);
            llvm::Value* rhs_data = llvm_utils->CreateLoad2(
                llvm_utils->character_type,
                llvm_utils->create_gep2(llvm_type, src, 0));
            llvm::Value* rhs_len = llvm_utils->CreateLoad2(
                llvm::Type::getInt64Ty(context),
                llvm_utils->create_gep2(llvm_type, src, 1));
            llvm_utils->lfortran_str_copy_with_data(
                lhs_data, lhs_len, rhs_data, rhs_len, true, true);
        } else {
            src = llvm_utils->CreateLoad2(llvm_type, src);
            llvm_utils->deepcopy(nullptr, src, dst, type, type, module);
        }
        builder->CreateRetVoid();

        if (savedBB) {
            builder->SetInsertPoint(savedBB, savedBB->end());
        }
    }

    llvm::Function* LLVMStruct::define_intrinsic_type_allocate_function(ASR::ttype_t* type, llvm::Module* module)
    {
        llvm::FunctionType *funcType = llvm::FunctionType::get(
            llvm::Type::getVoidTy(context),
            {llvm_utils->i8_ptr->getPointerTo()},
            false
        );

        // Create the function in the module
        std::string func_name = "_allocate_" + ASRUtils::intrinsic_type_to_str_with_kind(
            type, ASRUtils::extract_kind_from_ttype_t(type));
        if (llvm::Function *existing = module->getFunction(func_name)) {
            return existing;
        }
        llvm::Function *func = llvm::Function::Create(
            funcType,
            llvm::Function::LinkOnceODRLinkage,
            func_name,
            module
        );
        return func;
    }

    void LLVMStruct::fill_intrinsic_type_allocate_body(ASR::ttype_t* ttype, llvm::Function* func, llvm::Module* module)
    {
        llvm::BasicBlock *savedBB = builder->GetInsertBlock();
        llvm::BasicBlock *entry = llvm::BasicBlock::Create(context, "entry", func);
        builder->SetInsertPoint(entry);

        // Get function argument (pointer to class(*) variable)
        llvm::Value* target_ptr = &*func->arg_begin();

        // The class wrapper type is {vptr_type, i8*}
        llvm::Type* class_type = llvm::StructType::get(context,
            { llvm_utils->vptr_type, llvm_utils->i8_ptr }, true);

        // Allocate class wrapper
        llvm::DataLayout data_layout(module->getDataLayout());
        int64_t wrapper_size = data_layout.getTypeAllocSize(class_type);
        llvm::Value* wrapper_malloc_size = llvm::ConstantInt::get(
            llvm_utils->getIntType(4), llvm::APInt(32, wrapper_size));
        llvm::Value* wrapper_ptr = LLVMArrUtils::lfortran_malloc(
            context, *module, *builder, wrapper_malloc_size);
        builder->CreateMemSet(wrapper_ptr, llvm::ConstantInt::get(
            context, llvm::APInt(8, 0)), wrapper_malloc_size, llvm::MaybeAlign());
        builder->CreateStore(wrapper_ptr, target_ptr);

        // Store VPtr
        llvm::Value* wrapper_typed = builder->CreateBitCast(wrapper_ptr, class_type->getPointerTo());
        ttype = ASRUtils::extract_type(ttype);
        int kind = ASRUtils::extract_kind_from_ttype_t(ttype);
        store_intrinsic_type_vptr(ttype, kind, wrapper_typed, module);

        // Allocate data buffer for the intrinsic type
        llvm::Type* data_type = ASRUtils::is_character(*ttype)
            ? llvm_utils->string_descriptor
            : llvm_utils->get_type_from_ttype_t_util(ttype, nullptr, module);
        int64_t data_size = data_layout.getTypeAllocSize(data_type);
        int64_t data_alloc_size = data_size ? data_size : 1;
        llvm::Value* data_malloc_size = llvm::ConstantInt::get(
            llvm_utils->getIntType(4), llvm::APInt(32, data_alloc_size));
        llvm::Value* data_ptr = LLVMArrUtils::lfortran_malloc(
            context, *module, *builder, data_malloc_size);
        builder->CreateMemSet(data_ptr, llvm::ConstantInt::get(
            context, llvm::APInt(8, 0)), data_malloc_size, llvm::MaybeAlign());

        // Store data pointer in class wrapper's second field
        llvm::Value* data_field = llvm_utils->create_gep2(class_type, wrapper_typed, 1);
        builder->CreateStore(data_ptr, data_field);

        builder->CreateRetVoid();

        if (savedBB) {
            builder->SetInsertPoint(savedBB, savedBB->end());
        }
    }

    void LLVMStruct::copy_dimension_descriptors(
            llvm::Type* llvm_array_type, llvm::Value* src, llvm::Value* dest,
            llvm::Module* module) {
        llvm::DataLayout data_layout(module->getDataLayout());
        llvm::Type* i32_ty = llvm_utils->getIntType(4);
        llvm::Value* src_dim_des_val = llvm_utils->arr_api->get_pointer_to_dimension_descriptor_array(
            llvm_array_type, src, true);
        llvm::Value* n_dims = llvm_utils->arr_api->get_rank(llvm_array_type, src, false);
        llvm::Value* dest_dim_des_val = llvm_utils->arr_api->get_pointer_to_dimension_descriptor_array(
            llvm_array_type, dest, true);
        llvm::Type* dim_des = llvm_utils->arr_api->get_dimension_descriptor_type(false);
        uint64_t dim_des_size = data_layout.getTypeAllocSize(dim_des);
        unsigned index_bit_width = llvm_utils->arr_api->get_index_type()->getIntegerBitWidth();

        llvm::Value* r = llvm_utils->CreateAlloca(i32_ty);
        builder->CreateStore(llvm::ConstantInt::get(context, llvm::APInt(32, 0)), r);
        llvm_utils->create_loop("copy_dim_desc", [&]() {
            return builder->CreateICmpSLT(
                llvm_utils->CreateLoad2(i32_ty, r), n_dims);
        }, [&]() {
            llvm::Value* r_val = llvm_utils->CreateLoad2(i32_ty, r);
            llvm::Value* src_dim_val = llvm_utils->create_ptr_gep2(dim_des, src_dim_des_val, r_val);
            llvm::Value* dest_dim_val = llvm_utils->create_ptr_gep2(dim_des, dest_dim_des_val, r_val);
            builder->CreateMemCpy(dest_dim_val, llvm::MaybeAlign(),
                src_dim_val, llvm::MaybeAlign(),
                llvm::ConstantInt::get(context, llvm::APInt(index_bit_width, dim_des_size)));
            builder->CreateStore(
                builder->CreateAdd(r_val, llvm::ConstantInt::get(context, llvm::APInt(32, 1))), r);
        });
        llvm_utils->arr_api->set_rank(llvm_array_type, dest, n_dims);
        builder->CreateStore(
            llvm_utils->arr_api->get_offset(llvm_array_type, src),
            llvm_utils->arr_api->get_offset(llvm_array_type, dest, false));
        builder->CreateStore(
            llvm_utils->arr_api->get_folded_offset(llvm_array_type, src),
            llvm_utils->arr_api->get_folded_offset(llvm_array_type, dest, false));
    }

    bool LLVMStruct::try_call_struct_defined_assignment(ASR::Struct_t* struct_t,
            llvm::Value* dest, llvm::Value* src, llvm::Module* module,
            bool value_is_class) {
        auto assignment = ASRUtils::resolve_struct_defined_assignment(
            struct_t, value_is_class);
        if (assignment.procedure == nullptr) {
            return false;
        }

        ASR::Function_t* func_t = assignment.procedure;
        ASR::symbol_t* matching_func_sym = &func_t->base;
        auto* assign_type = llvm_utils->get_function_type(*func_t, module);
        llvm::Value* assign_fn = nullptr;
        if (assignment.dispatch_binding) {
            create_new_vtable_for_struct_type(&struct_t->base, module);
            size_t pass_index = ASRUtils::get_pass_arg_index(
                &assignment.dispatch_binding->base);
            LCOMPILERS_ASSERT(pass_index < 2);
            auto* receiver = pass_index == 0 ? dest : src;
            auto* table = llvm_utils->CreateLoad2(llvm_utils->vptr_type,
                llvm_utils->create_gep2(llvm_utils->getClassType(struct_t), receiver, 0));
            auto offset = get_vtable_function_offset(
                &struct_t->base, assignment.dispatch_binding);
            auto* entry = llvm_utils->CreateLoad2(llvm_utils->i8_ptr,
                llvm_utils->create_ptr_gep2(llvm_utils->i8_ptr,
                    builder->CreateBitCast(table, llvm_utils->i8_ptr->getPointerTo()), offset));
            assign_fn = builder->CreateBitCast(entry, assign_type->getPointerTo());
        } else {
            // A deferred assignment's abstract interface declares no procedure.
            // Calling it would reference a symbol that is never defined.
            if (ASRUtils::is_abstract_interface(*func_t)) {
                return false;
            }
            // Prefer the already-emitted function from the codegen symbol table.
            uint64_t fh = get_hash((ASR::asr_t*)matching_func_sym);
            auto it = llvm_symtab_fn.find(fh);
            if (it != llvm_symtab_fn.end()) {
                assign_fn = it->second;
            } else {
                // Fallback: declare by mangled name (e.g. assign not yet visited).
                ASR::FunctionType_t* ftype =
                    ASR::down_cast<ASR::FunctionType_t>(func_t->m_function_signature);
                std::string func_name;
                if (ftype->m_abi == ASR::abiType::BindC) {
                    func_name = ftype->m_bindc_name ? ftype->m_bindc_name
                        : std::string(ASRUtils::symbol_name(matching_func_sym));
                } else {
                    ASR::symbol_t* owner = ASRUtils::get_asr_owner(matching_func_sym);
                    if (owner && ASR::is_a<ASR::Module_t>(*owner)) {
                        func_name = ASRUtils::cell_prefix(ASRUtils::symbol_symtab(owner))
                            + ASRUtils::mangle_module_symbol(
                                std::string(ASRUtils::symbol_name(owner)),
                                std::string(ASRUtils::symbol_name(matching_func_sym)));
                    } else {
                        func_name = std::string(ASRUtils::symbol_name(matching_func_sym));
                    }
                }
                assign_fn = module->getFunction(func_name);
                if (!assign_fn) {
                    assign_fn = llvm::Function::Create(assign_type,
                        llvm::Function::ExternalLinkage, func_name, module);
                }
                llvm_symtab_fn[fh] = llvm::cast<llvm::Function>(assign_fn);
            }
        }

        ASR::Variable_t* fn_lhs_var = ASRUtils::EXPR2VAR(func_t->m_args[0]);
        ASR::ttype_t* fn_lhs_type = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable(
                ASRUtils::type_get_past_pointer(fn_lhs_var->m_type)));
        bool fn_lhs_is_class = ASRUtils::is_class_type(fn_lhs_type);

        ASR::Variable_t* fn_rhs_var = ASRUtils::EXPR2VAR(func_t->m_args[1]);
        ASR::ttype_t* fn_rhs_type = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable(
                ASRUtils::type_get_past_pointer(fn_rhs_var->m_type)));
        bool fn_rhs_is_class = ASRUtils::is_class_type(fn_rhs_type);

        llvm::Type* struct_llvm =
            llvm_utils->name2dertype[get_type_key(struct_t)];
        llvm::Type* class_llvm = llvm_utils->getClassType(struct_t);

        // Defined-assignment formals take addresses; spill value-typed operands.
        auto ensure_ptr = [&](llvm::Value* v) -> llvm::Value* {
            if (v->getType()->isPointerTy()) {
                return v;
            }
            llvm::Value* tmp = llvm_utils->CreateAlloca(struct_llvm);
            builder->CreateStore(v, tmp);
            return tmp;
        };
        dest = ensure_ptr(dest);
        src = ensure_ptr(src);

        auto adjust_arg = [&](llvm::Value* v, bool fn_arg_is_class) -> llvm::Value* {
            if (value_is_class && !fn_arg_is_class) {
                llvm::Value* gep = llvm_utils->create_gep2(class_llvm, v, 1);
                return llvm_utils->CreateLoad2(struct_llvm->getPointerTo(), gep);
            } else if (!value_is_class && fn_arg_is_class) {
                return create_class_view(struct_t, v);
            }
            return v;
        };

        // Defined assignment runs inside the assignment statement. A poll in
        // the procedure must not abandon that statement.
        llvm_utils->emit_interrupt_defer(true);
        builder->CreateCall(assign_type, assign_fn, {
            builder->CreateBitCast(adjust_arg(dest, fn_lhs_is_class),
                assign_type->getParamType(0)),
            builder->CreateBitCast(adjust_arg(src, fn_rhs_is_class),
                assign_type->getParamType(1))
        });
        llvm_utils->emit_interrupt_defer(false);
        return true;
    }

    static bool is_false_i1(llvm::Value* flag) {
        auto* constant = llvm::dyn_cast<llvm::ConstantInt>(flag);
        return constant && constant->isZero();
    }

    void LLVMStruct::struct_deepcopy(ASR::expr_t* src_expr, llvm::Value* src, ASR::ttype_t* src_ty,
                                    ASR::ttype_t* dest_ty, llvm::Value* dest, llvm::Module* module,
                                    bool use_defined_assignment, llvm::Value* finalize_dest)
    {
        LCOMPILERS_ASSERT(ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(src_ty)));
        if (finalize_dest == nullptr) {
            finalize_dest = llvm::ConstantInt::getTrue(context);
        }
        ASR::Struct_t* struct_sym = ASR::down_cast<ASR::Struct_t>(
            ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(src_expr)));
        bool is_src_class = ASRUtils::is_class_type(ASRUtils::extract_type(src_ty));
        bool is_dest_class = ASRUtils::is_class_type(ASRUtils::extract_type(dest_ty));
        Allocator al(1024);

        if (ASRUtils::is_array(ASRUtils::type_get_past_allocatable_pointer(src_ty))) {
            bool is_descriptor_array = (ASRUtils::extract_physical_type(src_ty) ==
                                        ASR::array_physical_typeType::DescriptorArray);
            llvm::Type* llvm_data_type = llvm_utils->get_el_type(
                src_expr, ASRUtils::extract_type(src_ty), module);
            llvm::Type* llvm_array_type = llvm_utils->get_type_from_ttype_t_util(
                    src_expr, ASRUtils::type_get_past_allocatable_pointer(src_ty), module);
            if (LLVM::is_llvm_pointer(*src_ty)) {
                dest = llvm_utils->CreateLoad2(llvm_array_type->getPointerTo(), dest);
                src = llvm_utils->CreateLoad2(llvm_array_type->getPointerTo(), src);
            }

            llvm::Value* num_elements = nullptr;
            llvm::Value* dest_data = nullptr;
            llvm::Value* src_data = nullptr;
            llvm::DataLayout data_layout(module->getDataLayout());

            // Use descriptor's index type for consistent bit width (i32 or i64)
            llvm::Type* index_type = llvm_utils->arr_api->get_index_type();
            unsigned index_bit_width = index_type->getIntegerBitWidth();
            int index_kind = index_bit_width / 8;

            if (is_descriptor_array) {
                num_elements = llvm_utils->arr_api->get_array_size(llvm_array_type, src, nullptr, index_kind);
                dest_data = llvm_utils->CreateLoad2(llvm_data_type->getPointerTo(),
                                                    llvm_utils->arr_api->get_pointer_to_data(llvm_array_type, dest));
                src_data  = llvm_utils->CreateLoad2(llvm_data_type->getPointerTo(),
                                                    llvm_utils->arr_api->get_pointer_to_data(llvm_array_type, src));
            } else if (ASRUtils::is_fixed_size_array(src_ty)) {
                int64_t size = ASRUtils::get_fixed_size_of_array(src_ty);
                num_elements = llvm::ConstantInt::get(context, llvm::APInt(index_bit_width, size));
                src_data = llvm_utils->create_gep2(llvm_array_type, src, 0);
                dest_data = llvm_utils->create_gep2(llvm_array_type, dest, 0);
            } else {
                LCOMPILERS_ASSERT(false);
            }

            bool is_upoly = ASRUtils::is_unlimited_polymorphic_type(struct_sym);

            bool reallocates_elements = ASRUtils::is_allocatable(src_expr) && !is_upoly
                && !(is_src_class || is_dest_class);
            llvm::Value* old_dest_data = nullptr;
            llvm::Value* src_data_not_null = nullptr;
            if (reallocates_elements) {
                // Allocate a fresh zeroed buffer before the copy loop and defer
                // destroying the old destination buffer until after the loop so
                // `src_data` stays valid on self-assignment (`x = x`).
                old_dest_data = dest_data;
                llvm::Value* new_dest_data_slot = llvm_utils->CreateAlloca(
                    *builder, llvm_data_type->getPointerTo());
                builder->CreateStore(dest_data, new_dest_data_slot);
                src_data_not_null = builder->CreateICmpNE(
                    src_data, llvm::Constant::getNullValue(src_data->getType()));
                llvm_utils->create_if_else(src_data_not_null, [&]() {
                    uint64_t data_type_size = data_layout.getTypeAllocSize(llvm_data_type);
                    llvm::Value* total_memory = builder->CreateMul(num_elements,
                        llvm::ConstantInt::get(context, llvm::APInt(index_bit_width, data_type_size)));
                    llvm::Value* new_arr = LLVMArrUtils::lfortran_malloc(
                        context, *module, *builder, total_memory);
                    builder->CreateMemSet(new_arr,
                        llvm::ConstantInt::get(context, llvm::APInt(8, 0)),
                        total_memory, llvm::MaybeAlign());
                    builder->CreateStore(
                        builder->CreateBitCast(new_arr, llvm_data_type->getPointerTo()),
                        new_dest_data_slot);
                }, [&]() {});
                dest_data = llvm_utils->CreateLoad2(
                    llvm_data_type->getPointerTo(), new_dest_data_slot);
            }

            // Get Copy function (for non-unlimited polymorphic types)
            llvm::FunctionType* fnTy = llvm_utils->struct_copy_functype;

            // For unlimited polymorphic, handle specially with ONE-wrapper layout
            if (is_upoly) {
                // ONE-wrapper layout: src_data and dest_data each point to a single
                // wrapper {vptr, i8* data_ptr}. Data is contiguous at data_ptr.
                LLVMUtils::UpolyWrapperFields src_w =
                    llvm_utils->extract_upoly_wrapper(src_data, llvm_data_type);

                // Allocate dest data buffer = num_elements * elem_size
                llvm::Type* i64_ty = llvm::Type::getInt64Ty(context);
                llvm::Value* num_elems_64 = builder->CreateSExtOrTrunc(num_elements, i64_ty);
                llvm::Value* total_bytes = builder->CreateMul(num_elems_64, src_w.elem_size);
                llvm::Value* dest_raw_data = llvm_utils->allocate_zeroed_bytes(total_bytes);

                // Ensure dest has a wrapper allocated
                llvm::Value* dest_wrapper = dest_data;
                if (ASRUtils::is_allocatable(src_expr)) {
                    dest_wrapper = llvm_utils->alloc_zeroed_type(llvm_data_type);
                    builder->CreateStore(dest_wrapper,
                        llvm_utils->arr_api->get_pointer_to_data(llvm_array_type, dest));
                }

                // Copy vptr to dest wrapper and store data pointer
                builder->CreateStore(src_w.vptr, builder->CreateBitCast(
                    dest_wrapper, llvm_utils->vptr_type->getPointerTo()));
                builder->CreateStore(dest_raw_data,
                    llvm_utils->create_gep2(llvm_data_type, dest_wrapper, 1));

                // Loop: copy each data element using byte offsets
                llvm::Value* ui = llvm_utils->CreateAlloca(i64_ty);
                builder->CreateStore(llvm::ConstantInt::get(i64_ty, 0), ui);
                llvm_utils->create_loop("upoly_deepcopy", [&]() {
                    return builder->CreateICmpSLT(
                        llvm_utils->CreateLoad2(i64_ty, ui), num_elems_64);
                }, [&]() {
                    llvm::Value* ui_val = llvm_utils->CreateLoad2(i64_ty, ui);
                    llvm::Value* byte_offset = builder->CreateMul(ui_val, src_w.elem_size);
                    llvm::Value* src_elem = builder->CreateGEP(
                        llvm::Type::getInt8Ty(context), src_w.data, byte_offset);
                    llvm::Value* dest_elem = builder->CreateGEP(
                        llvm::Type::getInt8Ty(context), dest_raw_data, byte_offset);
                    // `dest_elem` points into freshly zeroed storage, so initialize
                    // its dynamic members before copying and do not finalize it.
                    call_struct_copy(src_w.vptr, src_elem, dest_elem,
                        llvm::ConstantInt::getFalse(context), true,
                        use_defined_assignment);
                    builder->CreateStore(
                        builder->CreateAdd(ui_val, llvm::ConstantInt::get(i64_ty, 1)), ui);
                });

                if (is_descriptor_array) {
                    copy_dimension_descriptors(llvm_array_type, src, dest, module);
                }
                return;
            }

            // Non-upoly class arrays also use ONE-wrapper layout:
            // a single wrapper {vptr, data_ptr} where data_ptr points to
            // a contiguous buffer of N elements.
            if (is_src_class && is_dest_class) {
                llvm::Type* actual_struct_type = llvm_utils->get_type_from_ttype_t_util(
                    struct_sym->m_struct_signature, &struct_sym->base, module);
                llvm::Type* i64_ty = llvm::Type::getInt64Ty(context);

                // Extract source wrapper fields
                llvm::Value* src_vptr = llvm_utils->CreateLoad2(llvm_utils->vptr_type,
                    builder->CreateBitCast(src_data, llvm_utils->vptr_type->getPointerTo()));
                llvm::Value* src_raw_data = llvm_utils->CreateLoad2(
                    actual_struct_type->getPointerTo(),
                    llvm_utils->create_gep2(llvm_data_type, src_data, 1));
                src_raw_data = builder->CreateBitCast(src_raw_data,
                    llvm::Type::getInt8Ty(context)->getPointerTo());

                llvm::Value* elem_size_val =
                    llvm_utils->get_class_type_size_from_vptr(src_vptr);

                // Allocate dest data buffer = num_elements * elem_size
                llvm::Value* num_elems_64 = builder->CreateSExtOrTrunc(num_elements, i64_ty);
                llvm::Value* total_bytes = builder->CreateMul(num_elems_64, elem_size_val);
                llvm::Value* dest_raw_data = llvm_utils->allocate_zeroed_bytes(total_bytes);

                // Ensure dest has a wrapper allocated
                llvm::Value* dest_wrapper = dest_data;
                if (ASRUtils::is_allocatable(src_expr) ||
                        ASRUtils::is_allocatable(dest_ty)) {
                    dest_wrapper = llvm_utils->alloc_zeroed_type(llvm_data_type);
                    builder->CreateStore(dest_wrapper,
                        llvm_utils->arr_api->get_pointer_to_data(llvm_array_type, dest));
                }

                // Copy vptr and store data pointer in dest wrapper
                builder->CreateStore(src_vptr, builder->CreateBitCast(
                    dest_wrapper, llvm_utils->vptr_type->getPointerTo()));
                builder->CreateStore(
                    builder->CreateBitCast(dest_raw_data, actual_struct_type->getPointerTo()),
                    llvm_utils->create_gep2(llvm_data_type, dest_wrapper, 1));

                // Loop: copy each element using byte offsets
                llvm::Value* ui = llvm_utils->CreateAlloca(i64_ty);
                builder->CreateStore(llvm::ConstantInt::get(i64_ty, 0), ui);
                llvm_utils->create_loop("class_deepcopy", [&]() {
                    return builder->CreateICmpSLT(
                        llvm_utils->CreateLoad2(i64_ty, ui), num_elems_64);
                }, [&]() {
                    llvm::Value* ui_val = llvm_utils->CreateLoad2(i64_ty, ui);
                    llvm::Value* byte_offset = builder->CreateMul(ui_val, elem_size_val);
                    llvm::Value* src_elem = builder->CreateGEP(
                        llvm::Type::getInt8Ty(context), src_raw_data, byte_offset);
                    llvm::Value* dest_elem = builder->CreateGEP(
                        llvm::Type::getInt8Ty(context), dest_raw_data, byte_offset);
                    // `dest_elem` points into freshly zeroed storage, so initialize
                    // its dynamic members before copying and do not finalize it.
                    call_struct_copy(src_vptr, src_elem, dest_elem,
                        llvm::ConstantInt::getFalse(context), true,
                        use_defined_assignment);
                    builder->CreateStore(
                        builder->CreateAdd(ui_val, llvm::ConstantInt::get(i64_ty, 1)), ui);
                });

                if (is_descriptor_array) {
                    copy_dimension_descriptors(llvm_array_type, src, dest, module);
                }
                return;
            }

            // Call this translation unit's copy function directly rather than
            // through the type's vtable, whose symbol is not owner-qualified
            // and can resolve to a same-named type of another module (#14543).
            // The copy function has internal linkage, so this always calls
            // the copy function of this type.
            llvm::Function* copy_fn = get_struct_copy_function(&struct_sym->base, module);

            // Deep copy each struct element
            llvm::BasicBlock *loopHead = llvm::BasicBlock::Create(context, "struct_deepcopy.loop.head");
            llvm::BasicBlock *loopBody = llvm::BasicBlock::Create(context, "struct_deepcopy.loop.body");
            llvm::BasicBlock *loopEnd  = llvm::BasicBlock::Create(context, "struct_deepcopy.loop.end");

            llvm::Value* i = llvm_utils->CreateAlloca(index_type);
            builder->CreateStore(llvm::ConstantInt::get(context, llvm::APInt(index_bit_width, 0)), i);

            // head
            llvm_utils->start_new_block(loopHead);
            llvm::Value* i_val = llvm_utils->CreateLoad2(index_type, i);
            llvm::Value* cond = builder->CreateICmpSLT(i_val, num_elements);
            llvm::Value* src_not_null = builder->CreateICmpNE(
                src_data, llvm::Constant::getNullValue(src_data->getType())
            );
            cond = builder->CreateAnd(cond, src_not_null);
            builder->CreateCondBr(cond, loopBody, loopEnd);

            // body
            llvm_utils->start_new_block(loopBody);
            i_val = llvm_utils->CreateLoad2(index_type, i);
            llvm::Value* src_elem_ptr  = builder->CreateInBoundsGEP(llvm_data_type, src_data, i_val);
            llvm::Value* dest_elem_ptr = builder->CreateInBoundsGEP(llvm_data_type, dest_data, i_val);
            {
                    // Elements are struct values without a class wrapper.
                    ASR::ttype_t* elem_type = ASRUtils::extract_type(src_ty);
                    if (is_descriptor_array) {
                        allocate_struct_array_members(
                            struct_sym, dest_elem_ptr, elem_type, false);
                    }
                    llvm::Value* elem_finalize_dest = reallocates_elements
                        ? llvm::ConstantInt::getFalse(context)
                        : finalize_dest;
                    if (!is_src_class && !is_dest_class && !use_defined_assignment) {
                        // Call the type's copy function instead of expanding
                        // the element copy inline: inline expansion follows
                        // the type definition and never terminates for a
                        // type with an allocatable array component of its
                        // own type.
                        builder->CreateCall(fnTy, copy_fn, {
                            builder->CreateBitCast(src_elem_ptr, llvm_utils->i8_ptr),
                            builder->CreateBitCast(dest_elem_ptr, llvm_utils->i8_ptr),
                            elem_finalize_dest});
                    } else if (!is_src_class && !is_dest_class) {
                        // A copy that uses defined assignment for components
                        // calls the type's value copy function, for the same
                        // reason, without initializing the element's storage
                        // again.
                        llvm::Type* i1 = llvm::Type::getInt1Ty(context);
                        llvm::Function* value_copy_fn =
                            get_struct_value_copy_function(&struct_sym->base, module);
                        builder->CreateCall(value_copy_fn, {
                            builder->CreateBitCast(src_elem_ptr, llvm_utils->i8_ptr),
                            builder->CreateBitCast(dest_elem_ptr, llvm_utils->i8_ptr),
                            llvm::ConstantInt::getFalse(i1), llvm::ConstantInt::getTrue(i1),
                            elem_finalize_dest});
                    } else {
                        // Mixed class/type copy: expand inline. This
                        // terminates, because nested array components are
                        // copied by calling a copy function (the branch
                        // above, or through the vtable for class elements).
                        llvm_utils->deepcopy(src_expr, src_elem_ptr, dest_elem_ptr,
                            ASRUtils::extract_type(dest_ty), elem_type, module,
                            use_defined_assignment, elem_finalize_dest);
                    }
                }

            llvm::Value* i_next = builder->CreateAdd(i_val, llvm::ConstantInt::get(context, llvm::APInt(index_bit_width, 1)));
            builder->CreateStore(i_next, i);
            builder->CreateBr(loopHead);

            // end
            llvm_utils->start_new_block(loopEnd);

            if (reallocates_elements) {
                llvm_utils->create_if_else(src_data_not_null, [&]() {
                    // Finalize and free the old array buffer now that the copy
                    // loop has finished reading `src_data`, then install the
                    // replacement buffer into `dest`.
                    ASR::ttype_t* arr_ty = ASRUtils::type_get_past_allocatable_pointer(src_ty);
                    llvm_utils->create_if_else(builder->CreateIsNotNull(old_dest_data), [&]() {
                        destroy_allocated_struct_array_data(
                            dest, old_dest_data, arr_ty, struct_sym, finalize_dest);
                    }, [](){});
                    llvm_utils->arr_api->reset_is_allocated_flag(llvm_array_type, dest, llvm_data_type);
                    builder->CreateStore(dest_data,
                        llvm_utils->arr_api->get_pointer_to_data(llvm_array_type, dest));
                    llvm::Value* offset_val = llvm_utils->arr_api->get_offset(llvm_array_type, dest, false);
                    builder->CreateStore(llvm::ConstantInt::get(context, llvm::APInt(64, 0)),
                                            offset_val);
                    llvm_utils->arr_api->update_folded_offset_dynamic(llvm_array_type, dest,
                        llvm_utils->arr_api->get_rank(llvm_array_type, dest));
                }, [&]() {});
            }

            if (is_descriptor_array) {
                copy_dimension_descriptors(llvm_array_type, src, dest, module);
            }
        } else {
            // F2023 7.5.6.3 finalizes the variable after expr is evaluated, so the
            // value is first copied into storage that the variable's final
            // subroutines cannot reach. Like other compiler copies, the snapshot is
            // defined without defined assignment and released without finalization.
            llvm::Value* value_snapshot = nullptr;
            ASR::Struct_t* snapshot_struct = struct_sym;
            if (!is_false_i1(finalize_dest) && !is_src_class && src->getType()->isPointerTy() &&
                    !ASRUtils::is_unlimited_polymorphic_type(struct_sym) &&
                    ASRUtils::struct_needs_finalization(&struct_sym->base)) {
                llvm::Type* value_type = llvm_utils->getStructType(struct_sym, module);
                value_snapshot = llvm_utils->CreateAlloca(value_type);
                // Not a store of a zero constant: LLVM splits it into one store per
                // array element, which takes very long for a large component.
                builder->CreateMemSet(value_snapshot,
                    llvm::ConstantInt::get(context, llvm::APInt(8, 0)),
                    module->getDataLayout().getTypeAllocSize(value_type),
                    llvm::MaybeAlign());
                allocate_struct_members(struct_sym, value_snapshot, struct_sym->m_struct_signature);
                struct_deepcopy(src_expr, src, src_ty, src_ty,
                    builder->CreateBitCast(value_snapshot, src->getType()), module, false,
                    llvm::ConstantInt::getFalse(context));
                src = builder->CreateBitCast(value_snapshot, src->getType());
            }
            call_struct_finalize_fn_if(finalize_dest, dest, dest_ty,
                ASR::down_cast<ASR::Struct_t>(
                    ASRUtils::symbol_get_past_external(
                        ASRUtils::get_struct_sym_from_struct_expr(src_expr)))); /*Assume src and dest are same*/
            if (ASRUtils::is_class_type(ASRUtils::extract_type(dest_ty))) {
                if (!ASRUtils::is_value_constant(src_expr)) {
                    // Store Vptr from src to dest
                    if (ASRUtils::is_class_type(ASRUtils::extract_type(src_ty))) {
                        llvm::Value* vptr = builder->CreateBitCast(src, llvm_utils->vptr_type->getPointerTo());
                        vptr = llvm_utils->CreateLoad2(llvm_utils->vptr_type, vptr);
                        builder->CreateStore(vptr, builder->CreateBitCast(
                            dest, llvm_utils->vptr_type->getPointerTo()));
                    } else {
                        builder->CreateStore(get_pointer_to_method(ASRUtils::symbol_get_past_external(
                            ASRUtils::get_struct_sym_from_struct_expr(src_expr)), module),
                            builder->CreateBitCast(dest, llvm_utils->vptr_type->getPointerTo()));
                    }
                }
            }
            
            bool is_upoly = ASRUtils::is_unlimited_polymorphic_type(struct_sym);
            if (is_upoly || (is_src_class && is_dest_class)) {
                // For unlimited polymorphic structs or class-to-class copy,
                // we need to copy from vtable copy function to handle derived types
                llvm::Value* vptr = builder->CreateBitCast(src, llvm_utils->vptr_type->getPointerTo());
                vptr = llvm_utils->CreateLoad2(llvm_utils->vptr_type, vptr);
                llvm::FunctionType* fnTy = llvm_utils->struct_copy_functype;
                llvm::PointerType *fnPtrTy = llvm::PointerType::get(fnTy, 0);
                llvm::Value* fn = llvm_utils->CreateLoad2(
                    llvm::FunctionType::get(llvm_utils->getIntType(4), {}, true)->getPointerTo(), vptr);
                fn = builder->CreateBitCast(fn, fnPtrTy);
                llvm::Type* poly_llvm_type = llvm_utils->getClassType(struct_sym, false);
                llvm::Value* src_ptr;
                llvm::Value* dest_ptr;
                if (is_upoly) {
                    src_ptr = llvm_utils->CreateLoad2(llvm_utils->i8_ptr,
                        llvm_utils->create_gep2(poly_llvm_type, src, 1));
                    dest_ptr = llvm_utils->CreateLoad2(llvm_utils->i8_ptr,
                        llvm_utils->create_gep2(poly_llvm_type, dest, 1));
                } else {
                    llvm::Type* struct_llvm_type = llvm_utils->getStructType(struct_sym, module);
                    src_ptr = llvm_utils->CreateLoad2(struct_llvm_type->getPointerTo(),
                        llvm_utils->create_gep2(poly_llvm_type, src, 1));
                    dest = builder->CreateBitCast(dest, poly_llvm_type->getPointerTo());
                    dest_ptr = llvm_utils->CreateLoad2(struct_llvm_type->getPointerTo(),
                        llvm_utils->create_gep2(poly_llvm_type, dest, 1));
                    src_ptr = builder->CreateBitCast(src_ptr, llvm_utils->i8_ptr);
                    dest_ptr = builder->CreateBitCast(dest_ptr, llvm_utils->i8_ptr);
                }

                if (use_defined_assignment) {
                    call_struct_copy(vptr, src_ptr, dest_ptr, finalize_dest, false, true);
                } else {
                    builder->CreateCall(fnTy, fn, {src_ptr, dest_ptr, finalize_dest});
                }
                return ;
            }

            if (is_src_class) {
                llvm::Type* actual_struct_type = llvm_utils->get_type_from_ttype_t_util(
                    struct_sym->m_struct_signature, &struct_sym->base, module);
                src = llvm_utils->CreateLoad2(actual_struct_type->getPointerTo(),
                    llvm_utils->create_gep2(llvm_utils->getClassType(struct_sym, false), src, 1));
            }
            if (is_dest_class) {
                llvm::Type* actual_struct_type = llvm_utils->get_type_from_ttype_t_util(
                     struct_sym->m_struct_signature, &struct_sym->base, module);
                dest = llvm_utils->CreateLoad2(actual_struct_type->getPointerTo(),
                    llvm_utils->create_gep2(llvm_utils->getClassType(struct_sym, false), dest, 1));
            }

            std::string der_type_name = get_type_key(struct_sym);
            while( struct_sym != nullptr ) {
                for (size_t i = 0; i < struct_sym->n_members; i++) {
                    std::string mem_name = struct_sym->m_members[i];
                    ASR::symbol_t *mem_sym = struct_sym->m_symtab->get_symbol(mem_name);
                    int mem_idx = 0;
                    mem_idx = llvm_utils->name2memidx[der_type_name][mem_name];
                    llvm::Value* src_member = nullptr;
                    if (!src->getType()->isPointerTy()) {
                        src_member = builder->CreateExtractValue(src, {static_cast<unsigned int>(mem_idx)});
                    } else {
                        src_member = llvm_utils->create_gep2(llvm_utils->name2dertype[der_type_name], src, mem_idx);
                    }
                    llvm::Type *mem_type = llvm_utils->get_type_from_ttype_t_util(ASRUtils::get_expr_from_sym(al, mem_sym),
                        ASRUtils::symbol_type(mem_sym), module);
                    ASR::ttype_t* member_type = ASRUtils::symbol_type(mem_sym);
                    if (ASRUtils::is_inline_character_struct_member(
                            struct_sym, member_type)) {
                        llvm::Type* inline_type = llvm_utils->name2dertype[
                            der_type_name]->getElementType(mem_idx);
                        if (src_member->getType()->isPointerTy()) {
                            src_member = llvm_utils->CreateLoad2(inline_type, src_member);
                        }
                        llvm::Value* dest_member = llvm_utils->create_gep2(
                            llvm_utils->name2dertype[der_type_name], dest, mem_idx);
                        builder->CreateStore(src_member, dest_member);
                        continue;
                    }
                    if( !LLVM::is_llvm_struct(member_type) &&
                        !ASRUtils::is_array(member_type) &&
                        !ASRUtils::is_pointer(member_type) &&
                        !ASRUtils::is_descriptorString(member_type) &&
                        src->getType()->isPointerTy()) {
                        src_member = llvm_utils->CreateLoad2(mem_type, src_member);
                    }
                    if( (ASRUtils::is_pointer(member_type) ||
                         LLVM::is_inline_descriptor_array(*member_type)) &&
                        !src->getType()->isPointerTy() ) {
                        // When src is a struct value (not a pointer),
                        // extractvalue yields the member value itself.
                        // deepcopy expects a pointer to it, so store into a
                        // temporary alloca.
                        llvm::Value* tmp = llvm_utils->CreateAlloca(src_member->getType());
                        builder->CreateStore(src_member, tmp);
                        src_member = tmp;
                    }
                    llvm::Value* dest_member = llvm_utils->create_gep2(
                        llvm_utils->name2dertype[der_type_name], dest, mem_idx);
                    llvm::Value* dest_member_orig = dest_member;
                    llvm::Value* is_allocated = llvm::ConstantInt::get(llvm::Type::getInt1Ty(context), 1);

                    if (ASRUtils::is_allocatable(member_type)) {
                        if (ASRUtils::is_array(member_type)) {
                            llvm::Value* src_descr = src_member;
                            if (src_descr->getType()->isPointerTy() &&
                                LLVM::is_llvm_pointer(*member_type)) {
                                src_descr = llvm_utils->CreateLoad2(mem_type, src_descr);
                            }
                            is_allocated = llvm_utils->arr_api->get_is_allocated_flag(src_descr, ASRUtils::EXPR(ASR::make_Var_t(al, mem_sym->base.loc, mem_sym)));
                        } else {
                            is_allocated = builder->CreateICmpNE(
                                builder->CreatePtrToInt(src_member, llvm::Type::getInt64Ty(context)),
                                llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 0)));
                        }
                    }

                    if (!ASRUtils::is_pointer(member_type) && 
                            ASR::is_a<ASR::StructType_t>(
                                *ASRUtils::type_get_past_allocatable(member_type))) {
                        llvm::Value* dest_member_ptr = dest_member;
                        const bool is_allocatable_class =
                            ASRUtils::is_allocatable(member_type) &&
                            ASRUtils::is_class_type(ASRUtils::extract_type(member_type));
                        const bool reallocate_allocatable_scalar =
                            is_allocatable_class ||
                            (ASRUtils::is_allocatable(member_type) && use_defined_assignment);
                        // The member is finalized with `dest`, unless it is an
                        // unallocated allocatable component (which the copy
                        // allocates) or an allocatable component that allocates
                        // a fresh replacement and finalizes/frees the old
                        // object separately (F2018 10.2.1.3 p15).
                        llvm::Value* finalize_member = finalize_dest;
                        if (ASRUtils::is_allocatable(member_type)) {
                            dest_member = llvm_utils->CreateLoad2(mem_type, dest_member);
                            if (reallocate_allocatable_scalar) {
                                finalize_member = llvm::ConstantInt::getFalse(context);
                            } else {
                                llvm::ConstantInt* finalize_dest_constant =
                                    llvm::dyn_cast<llvm::ConstantInt>(finalize_dest);
                                bool member_may_need_finalization =
                                    ASRUtils::struct_needs_finalization(
                                        ASR::down_cast<ASR::Variable_t>(mem_sym)->m_type_declaration);
                                if (member_may_need_finalization &&
                                        !(finalize_dest_constant && finalize_dest_constant->isZero())) {
                                    finalize_member = builder->CreateAnd(
                                        builder->CreateICmpNE(dest_member,
                                            llvm::Constant::getNullValue(dest_member->getType())),
                                        finalize_dest);
                                }
                            }
                        }
                        llvm::Value* dest_member_copy = dest_member;
                        ASR::symbol_t* mem_struct = ASRUtils::symbol_get_past_external(
                            ASR::down_cast<ASR::Variable_t>(mem_sym)->m_type_declaration);
                        ASR::Struct_t* mem_struct_t = ASR::down_cast<ASR::Struct_t>(mem_struct);
                        llvm_utils->create_if_else(is_allocated, [&]() {
                            // Call Struct Copy function for struct type members
                            llvm::Type *struct_type = llvm_utils->get_type_from_ttype_t_util(
                                ASRUtils::extract_type(member_type), mem_struct, module);

                            // Reallocate LHS type/class scalar members
                            llvm::Value* new_dest_member = nullptr;
                            if (ASRUtils::is_allocatable(member_type)) {
                                // Use runtime allocate function for class to class deep copy.
                                // Allocate into a temporary slot so that `src_member` remains
                                // valid on self-assignment (`x = x`) until the copy finishes,
                                // then finalize and free the old destination component.
                                if (is_allocatable_class) {
                                    llvm::Value* new_dest_slot = llvm_utils->CreateAlloca(mem_type);
                                    llvm::FunctionType* fnTy = llvm::FunctionType::get(
                                        llvm::Type::getVoidTy(context), {llvm_utils->i8_ptr->getPointerTo()}, false);
                                    llvm::PointerType *fnPtrTy = llvm::PointerType::get(fnTy, 0);
                                    llvm::PointerType *fnPtrPtrTy = llvm::PointerType::get(fnPtrTy, 0);
                                    llvm::PointerType *fnPtrPtrPtrTy = llvm::PointerType::get(fnPtrPtrTy, 0);
                                    llvm::Value* vtable_ptr = builder->CreateBitCast(src_member, fnPtrPtrPtrTy);
                                    vtable_ptr = llvm_utils->CreateLoad2(fnPtrPtrTy, vtable_ptr);
                                    llvm::Value* fn = llvm_utils->create_ptr_gep2(fnPtrTy, vtable_ptr, 1);
                                    fn = llvm_utils->CreateLoad2(fnPtrTy, fn);
                                    builder->CreateCall(fnTy, fn, {builder->CreateBitCast(
                                        new_dest_slot, llvm_utils->i8_ptr->getPointerTo())});
                                    new_dest_member = llvm_utils->CreateLoad2(struct_type->getPointerTo(), new_dest_slot);
                                    dest_member = new_dest_member;
                                } else if (reallocate_allocatable_scalar) {
                                    // F2018 10.2.1.3 p15 & 20.6.5 (19): deallocate an
                                    // existing allocatable component, allocate a fresh
                                    // object with default initialization, then invoke
                                    // defined assignment. Allocate the replacement first
                                    // so `src_member` stays valid on self-assignment,
                                    // then finalize and free `dest_member_copy` after.
                                    llvm::DataLayout data_layout(module->getDataLayout());
                                    int64_t type_size = data_layout.getTypeAllocSize(struct_type);
                                    int64_t alloc_size = type_size ? type_size : 1;
                                    llvm::Value* malloc_size = llvm::ConstantInt::get(
                                        llvm_utils->getIntType(4), llvm::APInt(32, alloc_size));
                                    llvm::Value* malloc_ptr = LLVMArrUtils::lfortran_malloc(
                                        context, *module, *builder, malloc_size);
                                    builder->CreateMemSet(malloc_ptr, llvm::ConstantInt::get(
                                        context, llvm::APInt(8, 0)), malloc_size, llvm::MaybeAlign());
                                    malloc_ptr = builder->CreateBitCast(malloc_ptr, struct_type->getPointerTo());
                                    allocate_struct_array_members(mem_struct_t, malloc_ptr, ASRUtils::symbol_type(mem_struct), false);
                                    new_dest_member = malloc_ptr;
                                    dest_member = new_dest_member;
                                } else {
                                    llvm::Value* is_unallocated = builder->CreateICmpEQ(
                                        builder->CreatePtrToInt(dest_member, llvm::Type::getInt64Ty(context)),
                                        llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 0)));
                                    llvm_utils->create_if_else(is_unallocated, [&]() {
                                        // Allocate Scalar at runtime
                                        llvm::DataLayout data_layout(module->getDataLayout());
                                        int64_t type_size = data_layout.getTypeAllocSize(struct_type);
                                        int64_t alloc_size = type_size ? type_size : 1;
                                        llvm::Value* malloc_size = llvm::ConstantInt::get(
                                            llvm_utils->getIntType(4), llvm::APInt(32, alloc_size));
                                        llvm::Value* malloc_ptr = LLVMArrUtils::lfortran_malloc(
                                            context, *module, *builder, malloc_size);
                                        builder->CreateMemSet(malloc_ptr, llvm::ConstantInt::get(
                                            context, llvm::APInt(8, 0)), malloc_size, llvm::MaybeAlign());
                                        malloc_ptr = builder->CreateBitCast(malloc_ptr, struct_type->getPointerTo());
                                        builder->CreateStore(malloc_ptr, dest_member_orig);
                                        // dest_member = malloc_ptr;
                                        allocate_struct_array_members(mem_struct_t, malloc_ptr, ASRUtils::symbol_type(mem_struct), false);
                                    }, [=]() {});
                                    // Reload target_struct after allocation
                                    dest_member = llvm_utils->CreateLoad2(struct_type->getPointerTo(), dest_member_orig);
                                }
                            }

                            // F2023 10.2.1.3: use defined assignment for struct
                            // components that have a type-bound assignment(=).
                            if (!(use_defined_assignment &&
                                    try_call_struct_defined_assignment(
                                        mem_struct_t, dest_member, src_member,
                                        module,
                                        ASRUtils::is_class_type(
                                            ASRUtils::extract_type(member_type))))) {
                                // Get Copy function pointer
                                llvm::FunctionType* fnTy = llvm_utils->struct_copy_functype;
                                llvm::PointerType *fnPtrTy = llvm::PointerType::get(fnTy, 0);
                                llvm::PointerType *fnPtrPtrTy = llvm::PointerType::get(fnPtrTy, 0);
                                llvm::PointerType *fnPtrPtrPtrTy = llvm::PointerType::get(fnPtrPtrTy, 0);
                                llvm::Value* vtable_ptr;

                                if (ASRUtils::is_class_type(ASRUtils::extract_type(member_type))) {
                                    vtable_ptr = builder->CreateBitCast(src_member, fnPtrPtrPtrTy);
                                    vtable_ptr = llvm_utils->CreateLoad2(fnPtrPtrTy, vtable_ptr);
                                    // get struct actual pointers from class wrappers
                                    src_member = llvm_utils->create_gep2(struct_type, src_member, 1);
                                    src_member = llvm_utils->CreateLoad2(
                                        llvm_utils->get_type_from_ttype_t_util(
                                            ASRUtils::symbol_type(mem_struct), mem_struct, module)->getPointerTo(),
                                        src_member);
                                    dest_member = llvm_utils->create_gep2(struct_type, dest_member, 1);
                                    dest_member = llvm_utils->CreateLoad2(
                                        llvm_utils->get_type_from_ttype_t_util(
                                            ASRUtils::symbol_type(mem_struct), mem_struct, module)->getPointerTo(),
                                        dest_member);
                                } else {
                                    vtable_ptr = get_pointer_to_method(mem_struct, module);
                                    vtable_ptr = builder->CreateBitCast(vtable_ptr, fnPtrPtrTy);
                                }
                                src_member = builder->CreateBitCast(src_member, llvm_utils->i8_ptr);
                                dest_member = builder->CreateBitCast(dest_member, llvm_utils->i8_ptr);
                                call_struct_copy(vtable_ptr, src_member, dest_member,
                                    finalize_member, false, use_defined_assignment);
                            }

                            if (reallocate_allocatable_scalar) {
                                finalizer_instnace.finalize_allocatable_component(
                                    dest_member_copy, member_type, mem_struct_t, finalize_dest);
                                builder->CreateStore(new_dest_member, dest_member_orig);
                            }
                        }, [&]() {
                            if (ASRUtils::is_allocatable(member_type)) {
                                // If source allocatable struct is not allocated, finalize
                                // and deallocate the old destination allocatable struct.
                                finalizer_instnace.finalize_allocatable_component(
                                    dest_member_copy, member_type, mem_struct_t, finalize_dest);
                                builder->CreateStore(llvm::ConstantPointerNull::getNullValue(mem_type), dest_member_ptr);
                            }
                        });
                    } else {
                        // If member is allocatable string, we need to check if it is allocated before copying
                        bool is_alloc_str_only = false;
                        if (ASRUtils::is_allocatable(ASRUtils::symbol_type(mem_sym)) && !ASRUtils::is_array(ASRUtils::symbol_type(mem_sym)) &&
                            ASR::is_a<ASR::String_t>(*ASRUtils::extract_type(ASRUtils::symbol_type(mem_sym)))) {
                            is_alloc_str_only = true;
                            std::vector<llvm::Value*> idx_vec = {
                                llvm::ConstantInt::get(context, llvm::APInt(32, 0)),
                                llvm::ConstantInt::get(context, llvm::APInt(32, 0))};
                            llvm::Value* src_member_char = builder->CreateGEP(mem_type, src_member, idx_vec);;
                            src_member_char = llvm_utils->CreateLoad2(
                                llvm::Type::getInt8Ty(context)->getPointerTo(), src_member_char);
                            is_allocated = builder->CreateICmpNE(
                                builder->CreatePtrToInt(src_member_char, llvm::Type::getInt64Ty(context)),
                                llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 0)));
                        }
                        // A scalar allocatable member of intrinsic type is a bare
                        // pointer in the struct layout, so copying the member as-is
                        // would make source and destination share one allocation
                        // (and free it twice). Give the destination its own storage
                        // and copy the value into it.
                        ASR::ttype_t* mem_elem_type = ASRUtils::extract_type(member_type);
                        bool is_alloc_scalar_intrinsic =
                            ASRUtils::is_allocatable(member_type) &&
                            !ASRUtils::is_array(member_type) &&
                            (ASR::is_a<ASR::Integer_t>(*mem_elem_type) ||
                             ASR::is_a<ASR::UnsignedInteger_t>(*mem_elem_type) ||
                             ASR::is_a<ASR::Real_t>(*mem_elem_type) ||
                             ASR::is_a<ASR::Complex_t>(*mem_elem_type) ||
                             ASR::is_a<ASR::Logical_t>(*mem_elem_type));
                        llvm::Type* mem_elem_llvm_type = nullptr;
                        if (is_alloc_scalar_intrinsic) {
                            mem_elem_llvm_type = llvm_utils->get_type_from_ttype_t_util(
                                ASRUtils::get_expr_from_sym(al, mem_sym), mem_elem_type, module);
                        }
                        llvm_utils->create_if_else(is_allocated, [&]() {
                            if (is_alloc_scalar_intrinsic) {
                                llvm::Value* dest_data = llvm_utils->CreateLoad2(
                                    mem_elem_llvm_type->getPointerTo(), dest_member);
                                llvm::Value* dest_is_null = builder->CreateICmpEQ(
                                    builder->CreatePtrToInt(dest_data, llvm::Type::getInt64Ty(context)),
                                    llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 0)));
                                llvm_utils->create_if_else(dest_is_null, [&]() {
                                    llvm::DataLayout data_layout(module->getDataLayout());
                                    llvm::Value* alloc_size = llvm::ConstantInt::get(
                                        llvm_utils->getIntType(4), llvm::APInt(32,
                                            data_layout.getTypeAllocSize(mem_elem_llvm_type)));
                                    llvm::Value* new_data = LLVMArrUtils::lfortran_malloc(
                                        context, *module, *builder, alloc_size);
                                    builder->CreateStore(builder->CreateBitCast(new_data,
                                        mem_elem_llvm_type->getPointerTo()), dest_member);
                                }, [](){});
                                dest_data = llvm_utils->CreateLoad2(
                                    mem_elem_llvm_type->getPointerTo(), dest_member);
                                builder->CreateStore(llvm_utils->CreateLoad2(
                                    mem_elem_llvm_type, src_member), dest_data);
                                return;
                            }
                            llvm_utils->deepcopy(ASRUtils::EXPR(ASR::make_Var_t(al, mem_sym->base.loc, mem_sym)), src_member, dest_member,
                            member_type, member_type,
                            module, use_defined_assignment, finalize_dest);
                        }, [&]() {
                            if (is_alloc_scalar_intrinsic) {
                                // The source component is unallocated, so the
                                // destination component must become unallocated too.
                                llvm::Value* dest_data = llvm_utils->CreateLoad2(
                                    mem_elem_llvm_type->getPointerTo(), dest_member);
                                llvm::Value* dest_not_null = builder->CreateICmpNE(
                                    builder->CreatePtrToInt(dest_data, llvm::Type::getInt64Ty(context)),
                                    llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 0)));
                                llvm_utils->create_if_else(dest_not_null, [&]() {
                                    llvm_utils->lfortran_free(dest_data);
                                }, [](){});
                                builder->CreateStore(llvm::ConstantPointerNull::get(
                                    mem_elem_llvm_type->getPointerTo()), dest_member);
                                return;
                            }
                            if (is_alloc_str_only) {
                                // If source allocatable string is not allocated, then
                                // deallocate the destination allocatable string
                                llvm::Value* str_data, *str_len;
                                std::tie(str_data, str_len) = llvm_utils->get_string_length_data(
                                    ASRUtils::get_string_type(member_type), dest_member, true, true);
                                builder->CreateCall(llvm_utils->_Deallocate(),
                                    {llvm_utils->get_allocator(module), builder->CreateLoad(llvm_utils->character_type, str_data)});
                                builder->CreateStore(llvm::ConstantPointerNull::getNullValue(llvm_utils->character_type), str_data);
                                builder->CreateStore(llvm::ConstantInt::get(llvm::Type::getInt64Ty(context),0), str_len);
                            } else if (ASRUtils::is_allocatable(member_type) && ASRUtils::is_array(member_type)) {
                                // If source allocatable array is not allocated, then
                                // deallocate the destination allocatable array and reset its descriptor
                                llvm::Value* dest_descr = dest_member;
                                if (dest_descr->getType()->isPointerTy() &&
                                        LLVM::is_llvm_pointer(*member_type)) {
                                    dest_descr = llvm_utils->CreateLoad2(mem_type, dest_descr);
                                }
                                llvm::Value* desc_not_null = builder->CreateICmpNE(
                                    builder->CreatePtrToInt(dest_descr, llvm::Type::getInt64Ty(context)),
                                    llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 0)));
                                llvm_utils->create_if_else(desc_not_null, [&]() {
                                    llvm::Type* llvm_array_type = llvm_utils->get_type_from_ttype_t_util(
                                        ASRUtils::get_expr_from_sym(al, mem_sym),
                                        ASRUtils::type_get_past_allocatable_pointer(member_type), module);
                                    if (ASRUtils::is_array_of_strings(member_type)) {
                                        llvm::Type* llvm_str_desc_type = llvm_utils->get_type_from_ttype_t_util(
                                            ASRUtils::get_expr_from_sym(al, mem_sym),
                                            ASRUtils::extract_type(member_type), module);
                                        llvm::Value* data_ptr_ptr = llvm_utils->arr_api->get_pointer_to_data(
                                            llvm_array_type, dest_descr);
                                        llvm::Value* dest_str_desc = llvm_utils->CreateLoad2(
                                            llvm_str_desc_type->getPointerTo(), data_ptr_ptr);
                                        llvm::Value* str_desc_not_null = builder->CreateICmpNE(
                                            builder->CreatePtrToInt(dest_str_desc, llvm::Type::getInt64Ty(context)),
                                            llvm::ConstantInt::get(llvm::Type::getInt64Ty(context), llvm::APInt(64, 0)));
                                        llvm_utils->create_if_else(str_desc_not_null, [&]() {
                                            llvm_utils->free_strings(ASRUtils::get_expr_from_sym(al, mem_sym), dest_descr);
                                        }, [](){});
                                    } else {
                                        llvm::Type* llvm_data_type = llvm_utils->get_el_type(
                                            ASRUtils::get_expr_from_sym(al, mem_sym),
                                            ASRUtils::extract_type(member_type), module);
                                        llvm::Value* data_ptr_ptr = llvm_utils->arr_api->get_pointer_to_data(
                                            llvm_array_type, dest_descr);
                                        llvm::Value* dest_data = llvm_utils->CreateLoad2(
                                            llvm_data_type->getPointerTo(), data_ptr_ptr);
                                        llvm::Value* data_not_null = builder->CreateICmpNE(
                                            dest_data, llvm::ConstantPointerNull::get(llvm_data_type->getPointerTo()));
                                        llvm_utils->create_if_else(data_not_null, [&]() {
                                            if (ASR::is_a<ASR::StructType_t>(
                                                    *ASRUtils::extract_type(member_type))) {
                                                auto* member_struct = ASR::down_cast<ASR::Struct_t>(
                                                    ASRUtils::symbol_get_past_external(
                                                        ASR::down_cast<ASR::Variable_t>(mem_sym)->m_type_declaration));
                                                ASR::ttype_t* member_arr_ty =
                                                    ASRUtils::type_get_past_allocatable_pointer(member_type);
                                                destroy_allocated_struct_array_data(
                                                    dest_descr, dest_data, member_arr_ty,
                                                    member_struct, finalize_dest);
                                            } else {
                                                llvm_utils->lfortran_free(dest_data);
                                            }
                                        }, [](){});
                                        llvm_utils->arr_api->reset_is_allocated_flag(llvm_array_type, dest_descr, llvm_data_type);
                                    }
                                }, [](){});
                            }
                        });
                    }
                }
                if( struct_sym->m_parent != nullptr ) {
                    // Parent component is the 0th member of the child struct
                    // (F2023 7.5.7.2 / 10.2.1.3).
                    if (src->getType()->isPointerTy()) {
                        src = llvm_utils->create_gep2(llvm_utils->name2dertype[get_type_key(struct_sym)], src, 0);
                    } else {
                        src = builder->CreateExtractValue(src, {0});
                    }
                    dest = llvm_utils->create_gep2(llvm_utils->name2dertype[get_type_key(struct_sym)], dest, 0);

                    ASR::Struct_t* parent_struct_type_t =
                        ASR::down_cast<ASR::Struct_t>(ASRUtils::symbol_get_past_external(struct_sym->m_parent));

                    if (use_defined_assignment &&
                            try_call_struct_defined_assignment(
                                parent_struct_type_t, dest, src, module,
                                /*value_is_class=*/false)) {
                        // Parent component fully handled by defined assignment.
                        struct_sym = nullptr;
                    } else {
                        der_type_name = get_type_key(parent_struct_type_t);
                        struct_sym = parent_struct_type_t;
                    }
                } else {
                    struct_sym = nullptr;
                }
            }
            if (value_snapshot) {
                builder->CreateCall(finalizer_instnace.get_storage_release_fn(
                    snapshot_struct->m_struct_signature, snapshot_struct),
                    {builder->CreateBitCast(value_snapshot, llvm_utils->i8_ptr)});
            }
        }

    }
    void LLVMStruct::destroy_allocated_struct_array_data(llvm::Value* desc,
            llvm::Value* data, ASR::ttype_t* arr_ty, ASR::Struct_t* struct_sym,
            llvm::Value* finalize_dest) {
        ASR::ttype_t* elem_ty = ASRUtils::extract_type(arr_ty);
        auto destroy_with_mode = [&](bool invoke_finalizers) {
            finalizer_instnace.with_final_subroutines(invoke_finalizers, [&]() {
                finalizer_instnace.finalize_before_deallocate(
                    desc, arr_ty, struct_sym, false);
            });
        };
        if (llvm::ConstantInt* finalize_dest_constant =
                llvm::dyn_cast<llvm::ConstantInt>(finalize_dest)) {
            destroy_with_mode(finalize_dest_constant->isOne());
        } else {
            llvm_utils->create_if_else(finalize_dest,
                [&]() { destroy_with_mode(true); },
                [&]() { destroy_with_mode(false); });
        }
        if (!ASRUtils::non_unlimited_polymorphic_class(elem_ty)) {
            // For non-unlimited polymorphic class arrays, finalize_before_deallocate
            // already frees the per-element payloads, consecutive struct block, and
            // wrapper itself; freeing `data` again would double-free.
            llvm_utils->lfortran_free(data);
        }
    }

    void LLVMStruct::call_struct_finalize_fn_if(llvm::Value* cond, llvm::Value* ptr,
            ASR::ttype_t* ty, ASR::Struct_t* struct_sym) {
        if (ASRUtils::is_pointer(ty) ||
                !LLVMFinalize::chain_has_final_procedure(struct_sym)) {
            return;
        }
        if (llvm::ConstantInt* cond_constant = llvm::dyn_cast<llvm::ConstantInt>(cond)) {
            if (cond_constant->isOne()) {
                call_struct_finalize_fn(ptr, ty, struct_sym);
            }
            return;
        }
        llvm_utils->create_if_else(cond, [&]() {
            call_struct_finalize_fn(ptr, ty, struct_sym);
        }, []() {});
    }

    void LLVMStruct::call_struct_finalize_fn(llvm::Value* ptr, ASR::ttype_t* ty, ASR::Struct_t* struct_sym) {
        if( ASRUtils::is_pointer(ty) ) return; // Final fn never invoked on pointers
        if (!LLVMFinalize::chain_has_final_procedure(struct_sym)) return;
        llvm_utils->validate_llvm_SSA(
            llvm_utils->get_type_from_ttype_t_util(ty, &struct_sym->base, llvm_utils->module)->getPointerTo(),
            ptr);
        llvm::Value* struct_ptr = ptr;
        if (ASRUtils::is_class_type(ASRUtils::extract_type(ty))) {
            llvm::Type* class_llvm_type = llvm_utils->getClassType(struct_sym, false);
            llvm::Type* data_ptr_type = llvm_utils->getStructType(
                struct_sym, llvm_utils->module, true);
            struct_ptr = llvm_utils->CreateLoad2(data_ptr_type,
                llvm_utils->create_gep2(class_llvm_type, ptr, 1));
        }
        // F2018 7.5.6.2: the final subroutine of the type is called, and then
        // the parent component is finalized as an entity of the parent type,
        // which calls the final subroutine of that type, and so on up.
        while (LLVMFinalize::chain_has_final_procedure(struct_sym)) {
            finalizer_instnace.call_scalar_final_procedure(struct_ptr, struct_sym);
            if (struct_sym->m_parent == nullptr) break;
            struct_ptr = llvm_utils->create_gep2(
                llvm_utils->getStructType(struct_sym, llvm_utils->module), struct_ptr, 0);
            struct_sym = ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(struct_sym->m_parent));
        }
    }

} // namespace LCompilers
