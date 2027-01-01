#include <map>
#include <string>
#include <vector>

#include <libasr/asr.h>
#include <libasr/asr_builder.h>
#include <libasr/asr_utils.h>
#include <libasr/containers.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/value_array_copy.h>

namespace LCompilers {
namespace {

struct ValueArrayCopyInfo {
    ASR::Variable_t* orig_var;
    ASR::Variable_t* copy_var;
    ASR::array_physical_typeType orig_phys_type;
    bool is_assumed_len_string;
};

ASR::ttype_t* replace_assumed_len_with_deferred(Allocator& al, ASR::ttype_t* t) {
    if (t == nullptr) return t;
    if (ASR::is_a<ASR::String_t>(*t)) {
        ASR::String_t* st = ASR::down_cast<ASR::String_t>(t);
        if (st->m_len_kind == ASR::string_length_kindType::AssumedLength) {
            return ASRUtils::TYPE(ASR::make_String_t(
                al, t->base.loc, st->m_kind, nullptr,
                ASR::string_length_kindType::DeferredLength,
                ASR::string_physical_typeType::DescriptorString));
        }
        return t;
    }
    if (ASR::is_a<ASR::Array_t>(*t)) {
        ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(t);
        ASR::ttype_t* new_elem = replace_assumed_len_with_deferred(al, arr->m_type);
        if (new_elem == arr->m_type) return t;
        Vec<ASR::dimension_t> new_dims;
        new_dims.reserve(al, arr->n_dims);
        ASRUtils::ExprStmtDuplicator duplicator(al);
        for (size_t d = 0; d < arr->n_dims; d++) {
            ASR::dimension_t dim;
            dim.loc = arr->m_dims[d].loc;
            dim.m_start = arr->m_dims[d].m_start
                ? duplicator.duplicate_expr(arr->m_dims[d].m_start) : nullptr;
            dim.m_length = arr->m_dims[d].m_length
                ? duplicator.duplicate_expr(arr->m_dims[d].m_length) : nullptr;
            new_dims.push_back(al, dim);
        }
        return ASRUtils::TYPE(ASR::make_Array_t(
            al, t->base.loc, new_elem, new_dims.p, new_dims.size(),
            arr->m_physical_type, arr->m_memory_space));
    }
    return t;
}

class ValueArrayExprReplacer : public ASR::BaseExprReplacer<ValueArrayExprReplacer> {
public:
    Allocator& al;
    const std::map<ASR::Variable_t*, ValueArrayCopyInfo>& copy_map;

    ValueArrayExprReplacer(
            Allocator& al_,
            const std::map<ASR::Variable_t*, ValueArrayCopyInfo>& copy_map_)
        : al(al_), copy_map(copy_map_) {}

    const ValueArrayCopyInfo* lookup_var(ASR::expr_t* expr) const {
        if (expr == nullptr || !ASR::is_a<ASR::Var_t>(*expr)) {
            return nullptr;
        }
        ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::Var_t>(expr)->m_v);
        if (sym == nullptr || !ASR::is_a<ASR::Variable_t>(*sym)) {
            return nullptr;
        }
        auto it = copy_map.find(ASR::down_cast<ASR::Variable_t>(sym));
        if (it == copy_map.end()) {
            return nullptr;
        }
        return &it->second;
    }

    ASR::expr_t* make_copy_var(const Location& loc, const ValueArrayCopyInfo& info) {
        return ASRUtils::EXPR(ASR::make_Var_t(al, loc, &info.copy_var->base));
    }

    ASR::expr_t* make_copy_in_orig_phys(const Location& loc, const ValueArrayCopyInfo& info) {
        ASR::expr_t* copy_var = make_copy_var(loc, info);
        if (info.orig_phys_type == ASR::array_physical_typeType::DescriptorArray) {
            return copy_var;
        }
        return ASRUtils::EXPR(ASR::make_ArrayPhysicalCast_t(
            al, loc, copy_var,
            ASR::array_physical_typeType::DescriptorArray,
            info.orig_phys_type,
            ASRUtils::duplicate_type(al, info.orig_var->m_type),
            nullptr));
    }

    void replace_IntrinsicElementalFunction(ASR::IntrinsicElementalFunction_t* x) {
        if (x->m_intrinsic_id ==
                static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::Present)) {
            // Keep present(v) referring to the original optional dummy argument.
            return;
        }
        ASR::BaseExprReplacer<ValueArrayExprReplacer>::replace_IntrinsicElementalFunction(x);
    }

    void replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t* x) {
        if (const ValueArrayCopyInfo* info = lookup_var(x->m_arg)) {
            if (x->m_new == ASR::array_physical_typeType::DescriptorArray) {
                *current_expr = make_copy_var(x->base.base.loc, *info);
                return;
            }
            x->m_arg = make_copy_var(x->m_arg->base.loc, *info);
            x->m_old = ASR::array_physical_typeType::DescriptorArray;
            return;
        }
        ASR::BaseExprReplacer<ValueArrayExprReplacer>::replace_ArrayPhysicalCast(x);
    }

    void replace_ArrayItem(ASR::ArrayItem_t* x) {
        if (const ValueArrayCopyInfo* info = lookup_var(x->m_v)) {
            x->m_v = make_copy_var(x->m_v->base.loc, *info);
            if (info->is_assumed_len_string) {
                x->m_type = replace_assumed_len_with_deferred(al, x->m_type);
            }
            for (size_t i = 0; i < x->n_args; i++) {
                ASR::expr_t** saved = current_expr;
                if (x->m_args[i].m_left) {
                    current_expr = &x->m_args[i].m_left;
                    replace_expr(x->m_args[i].m_left);
                }
                if (x->m_args[i].m_right) {
                    current_expr = &x->m_args[i].m_right;
                    replace_expr(x->m_args[i].m_right);
                }
                if (x->m_args[i].m_step) {
                    current_expr = &x->m_args[i].m_step;
                    replace_expr(x->m_args[i].m_step);
                }
                current_expr = saved;
            }
            return;
        }
        ASR::BaseExprReplacer<ValueArrayExprReplacer>::replace_ArrayItem(x);
    }

    void replace_ArraySection(ASR::ArraySection_t* x) {
        if (const ValueArrayCopyInfo* info = lookup_var(x->m_v)) {
            x->m_v = make_copy_var(x->m_v->base.loc, *info);
            if (info->is_assumed_len_string) {
                x->m_type = replace_assumed_len_with_deferred(al, x->m_type);
            }
            for (size_t i = 0; i < x->n_args; i++) {
                ASR::expr_t** saved = current_expr;
                if (x->m_args[i].m_left) {
                    current_expr = &x->m_args[i].m_left;
                    replace_expr(x->m_args[i].m_left);
                }
                if (x->m_args[i].m_right) {
                    current_expr = &x->m_args[i].m_right;
                    replace_expr(x->m_args[i].m_right);
                }
                if (x->m_args[i].m_step) {
                    current_expr = &x->m_args[i].m_step;
                    replace_expr(x->m_args[i].m_step);
                }
                current_expr = saved;
            }
            return;
        }
        ASR::BaseExprReplacer<ValueArrayExprReplacer>::replace_ArraySection(x);
    }

    void replace_ArraySize(ASR::ArraySize_t* x) {
        if (const ValueArrayCopyInfo* info = lookup_var(x->m_v)) {
            x->m_v = make_copy_var(x->m_v->base.loc, *info);
            if (x->m_dim) {
                ASR::expr_t** saved = current_expr;
                current_expr = &x->m_dim;
                replace_expr(x->m_dim);
                current_expr = saved;
            }
            return;
        }
        ASR::BaseExprReplacer<ValueArrayExprReplacer>::replace_ArraySize(x);
    }

    void replace_ArrayBound(ASR::ArrayBound_t* x) {
        if (const ValueArrayCopyInfo* info = lookup_var(x->m_v)) {
            x->m_v = make_copy_var(x->m_v->base.loc, *info);
            if (x->m_dim) {
                ASR::expr_t** saved = current_expr;
                current_expr = &x->m_dim;
                replace_expr(x->m_dim);
                current_expr = saved;
            }
            return;
        }
        ASR::BaseExprReplacer<ValueArrayExprReplacer>::replace_ArrayBound(x);
    }

    void replace_StringLen(ASR::StringLen_t* x) {
        if (const ValueArrayCopyInfo* info = lookup_var(x->m_arg)) {
            x->m_arg = make_copy_var(x->m_arg->base.loc, *info);
            return;
        }
        ASR::BaseExprReplacer<ValueArrayExprReplacer>::replace_StringLen(x);
    }

    void replace_StringSection(ASR::StringSection_t* x) {
        if (const ValueArrayCopyInfo* info = lookup_var(x->m_arg)) {
            x->m_arg = make_copy_var(x->m_arg->base.loc, *info);
            ASR::expr_t** saved = current_expr;
            if (x->m_start) {
                current_expr = &x->m_start;
                replace_expr(x->m_start);
            }
            if (x->m_end) {
                current_expr = &x->m_end;
                replace_expr(x->m_end);
            }
            current_expr = saved;
            return;
        }
        ASR::BaseExprReplacer<ValueArrayExprReplacer>::replace_StringSection(x);
    }

    void replace_StructInstanceMember(ASR::StructInstanceMember_t* x) {
        if (const ValueArrayCopyInfo* info = lookup_var(x->m_v)) {
            x->m_v = make_copy_var(x->m_v->base.loc, *info);
            return;
        }
        ASR::BaseExprReplacer<ValueArrayExprReplacer>::replace_StructInstanceMember(x);
    }

    void replace_Var(ASR::Var_t* x) {
        if (const ValueArrayCopyInfo* info = lookup_var(ASRUtils::EXPR((ASR::asr_t*)x))) {
            *current_expr = make_copy_in_orig_phys(x->base.base.loc, *info);
        }
    }
};

class ValueArrayStmtReplacer
        : public ASR::CallReplacerOnExpressionsVisitor<ValueArrayStmtReplacer> {
public:
    ValueArrayExprReplacer replacer;

    ValueArrayStmtReplacer(
            Allocator& al_,
            const std::map<ASR::Variable_t*, ValueArrayCopyInfo>& copy_map_)
        : replacer(al_, copy_map_) {}

    void call_replacer() {
        replacer.current_expr = current_expr;
        replacer.replace_expr(*current_expr);
    }

    void visit_Assignment(const ASR::Assignment_t& x) {
        ASR::Assignment_t& xx = const_cast<ASR::Assignment_t&>(x);
        if (const ValueArrayCopyInfo* info = replacer.lookup_var(xx.m_target)) {
            xx.m_target = replacer.make_copy_var(xx.m_target->base.loc, *info);
            current_expr = &xx.m_value;
            call_replacer();
            if (xx.m_overloaded) {
                visit_stmt(*xx.m_overloaded);
            }
            return;
        }
        ASR::CallReplacerOnExpressionsVisitor<ValueArrayStmtReplacer>::visit_Assignment(x);
    }

    void visit_Associate(const ASR::Associate_t& x) {
        ASR::Associate_t& xx = const_cast<ASR::Associate_t&>(x);
        if (const ValueArrayCopyInfo* info = replacer.lookup_var(xx.m_value)) {
            xx.m_value = replacer.make_copy_var(xx.m_value->base.loc, *info);
            current_expr = &xx.m_target;
            call_replacer();
            return;
        }
        ASR::CallReplacerOnExpressionsVisitor<ValueArrayStmtReplacer>::visit_Associate(x);
    }

    // Rewrite statements in the body of `fn` and any nested procedures,
    // without touching variable declarations (specification expressions such
    // as `integer :: w(size(v))` or entry-initialized locals must keep
    // referencing the incoming dummy `v`).
    void rewrite_function_bodies(ASR::Function_t& fn) {
        for (size_t i = 0; i < fn.n_body; i++) {
            visit_stmt(*fn.m_body[i]);
        }
        for (auto& item : fn.m_symtab->get_scope()) {
            if (ASR::is_a<ASR::Function_t>(*item.second)) {
                rewrite_function_bodies(*ASR::down_cast<ASR::Function_t>(item.second));
            }
        }
    }
};

class ValueArrayCopyVisitor : public ASR::BaseWalkVisitor<ValueArrayCopyVisitor> {
    Allocator& al;

public:
    explicit ValueArrayCopyVisitor(Allocator& al_) : al(al_) {}

    void visit_Template(const ASR::Template_t& /*x*/) {}
    void visit_Requirement(const ASR::Requirement_t& /*x*/) {}

    void visit_Function(const ASR::Function_t& x) {
        ASR::Function_t& fn = const_cast<ASR::Function_t&>(x);
        ASR::FunctionType_t* ft = ASRUtils::get_FunctionType(fn);
        bool eligible = fn.n_body > 0 &&
            ft->m_deftype != ASR::deftypeType::Interface &&
            ft->m_abi != ASR::abiType::BindC &&
            !ASRUtils::is_device_only_function(fn) &&
            !ASRUtils::is_bare_implicit_interface(fn);

        if (eligible) {
            std::vector<ValueArrayCopyInfo> copied;
            std::map<ASR::Variable_t*, ValueArrayCopyInfo> copy_map;

            for (size_t i = 0; i < fn.n_args; i++) {
                if (!ASR::is_a<ASR::Var_t>(*fn.m_args[i])) continue;
                ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(fn.m_args[i])->m_v);
                if (!ASR::is_a<ASR::Variable_t>(*sym)) continue;
                ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
                if (!v->m_value_attr) continue;
                if (!ASRUtils::is_array(v->m_type)) continue;
                if (ASRUtils::is_allocatable(v->m_type) ||
                        ASRUtils::is_pointer(v->m_type)) continue;

                ASR::Array_t* arr_t = ASR::down_cast<ASR::Array_t>(v->m_type);
                if (arr_t->m_physical_type == ASR::array_physical_typeType::AssumedRankArray ||
                        arr_t->m_physical_type == ASR::array_physical_typeType::UnboundedPointerArray) {
                    continue;
                }
                ASR::ttype_t* elem_t = arr_t->m_type;
                if (ASRUtils::is_class_type(elem_t)) {
                    continue;
                }

                const Location& loc = v->base.base.loc;
                bool is_assumed_len_string = false;
                ASR::ttype_t* copy_elem_t = nullptr;
                if (ASR::is_a<ASR::String_t>(*elem_t) &&
                        ASR::down_cast<ASR::String_t>(elem_t)->m_len_kind ==
                            ASR::string_length_kindType::AssumedLength) {
                    is_assumed_len_string = true;
                    ASR::String_t* st = ASR::down_cast<ASR::String_t>(elem_t);
                    copy_elem_t = ASRUtils::TYPE(ASR::make_String_t(
                        al, loc, st->m_kind, nullptr,
                        ASR::string_length_kindType::DeferredLength,
                        ASR::string_physical_typeType::DescriptorString));
                } else {
                    copy_elem_t = ASRUtils::duplicate_type(al, elem_t);
                }

                Vec<ASR::dimension_t> empty_dims;
                empty_dims.reserve(al, arr_t->n_dims);
                for (size_t d = 0; d < arr_t->n_dims; d++) {
                    ASR::dimension_t dim;
                    dim.loc = loc;
                    dim.m_start = nullptr;
                    dim.m_length = nullptr;
                    empty_dims.push_back(al, dim);
                }
                ASR::ttype_t* copy_arr_t = ASRUtils::TYPE(ASR::make_Array_t(
                    al, loc, copy_elem_t, empty_dims.p, empty_dims.size(),
                    ASR::array_physical_typeType::DescriptorArray,
                    arr_t->m_memory_space));
                ASR::ttype_t* copy_type = ASRUtils::TYPE(
                    ASR::make_Allocatable_t(al, loc, copy_arr_t));

                std::string copy_name = fn.m_symtab->get_unique_name(
                    std::string(v->m_name) + "_value_copy");
                ASR::symbol_t* copy_sym = ASR::down_cast<ASR::symbol_t>(
                    ASRUtils::make_Variable_t_util(
                        al, loc, fn.m_symtab, s2c(al, copy_name), nullptr, 0,
                        ASR::intentType::Local, nullptr, nullptr,
                        ASR::storage_typeType::Default, copy_type,
                        v->m_type_declaration, ASR::abiType::Source,
                        ASR::accessType::Private, ASR::presenceType::Required,
                        false, v->m_target_attr, false, nullptr,
                        false, false, false, ASR::pass_attrType::NotMethod, nullptr));
                fn.m_symtab->add_symbol(copy_name, copy_sym);
                ASR::Variable_t* v_copy = ASR::down_cast<ASR::Variable_t>(copy_sym);

                ValueArrayCopyInfo info{
                    v, v_copy, arr_t->m_physical_type, is_assumed_len_string};
                copied.push_back(info);
                copy_map[v] = info;
            }

            if (!copied.empty()) {
                // Rewrite all body references to `v` (and in nested functions)
                // before prepending the entry allocation and copy statements.
                ValueArrayStmtReplacer stmt_replacer(al, copy_map);
                stmt_replacer.rewrite_function_bodies(fn);

                Vec<ASR::stmt_t*> new_body;
                new_body.reserve(al, fn.n_body + copied.size() * 2);

                for (const ValueArrayCopyInfo& info : copied) {
                    ASR::Variable_t* v = info.orig_var;
                    ASR::Variable_t* v_copy = info.copy_var;
                    const Location& loc = v->base.base.loc;
                    ASRUtils::ASRBuilder b(al, loc);
                    ASR::Array_t* arr_t = ASR::down_cast<ASR::Array_t>(v->m_type);

                    ASR::expr_t* v_var = ASRUtils::EXPR(
                        ASR::make_Var_t(al, loc, &v->base));
                    ASR::expr_t* v_copy_var = ASRUtils::EXPR(
                        ASR::make_Var_t(al, loc, &v_copy->base));

                    Vec<ASR::dimension_t> alloc_dims;
                    alloc_dims.reserve(al, arr_t->n_dims);
                    for (size_t d = 0; d < arr_t->n_dims; d++) {
                        ASR::dimension_t dim;
                        dim.loc = loc;
                        dim.m_start = ASRUtils::EXPR(ASR::make_ArrayBound_t(
                            al, loc, v_var, b.i32(static_cast<int64_t>(d + 1)),
                            b.int_type(4), ASR::arrayboundType::LBound, nullptr));
                        dim.m_length = ASRUtils::EXPR(ASR::make_ArraySize_t(
                            al, loc, v_var, b.i32(static_cast<int64_t>(d + 1)),
                            b.int_type(4), nullptr));
                        alloc_dims.push_back(al, dim);
                    }

                    ASR::expr_t* len_expr = nullptr;
                    if (info.is_assumed_len_string) {
                        len_expr = ASRUtils::Max::create_extent(
                            al, b.StringLen(v_var));
                    }

                    Vec<ASR::alloc_arg_t> alloc_args;
                    alloc_args.reserve(al, 1);
                    ASR::alloc_arg_t alloc_arg;
                    alloc_arg.loc = loc;
                    alloc_arg.m_a = v_copy_var;
                    alloc_arg.m_dims = alloc_dims.p;
                    alloc_arg.n_dims = alloc_dims.size();
                    alloc_arg.m_len_expr = len_expr;
                    alloc_arg.m_type = nullptr;
                    alloc_arg.m_sym_subclass = nullptr;
                    alloc_arg.m_codims = nullptr;
                    alloc_arg.n_codims = 0;
                    alloc_args.push_back(al, alloc_arg);

                    ASR::stmt_t* alloc_stmt = ASRUtils::STMT(ASR::make_Allocate_t(
                        al, loc, alloc_args.p, alloc_args.size(),
                        nullptr, nullptr, nullptr));

                    ASR::expr_t* rhs = v_var;
                    if (info.orig_phys_type != ASR::array_physical_typeType::DescriptorArray) {
                        Vec<ASR::dimension_t> desc_dims;
                        desc_dims.reserve(al, arr_t->n_dims);
                        ASRUtils::ExprStmtDuplicator duplicator(al);
                        for (size_t d = 0; d < arr_t->n_dims; d++) {
                            ASR::dimension_t dim;
                            dim.loc = arr_t->m_dims[d].loc;
                            dim.m_start = arr_t->m_dims[d].m_start
                                ? duplicator.duplicate_expr(arr_t->m_dims[d].m_start) : nullptr;
                            dim.m_length = arr_t->m_dims[d].m_length
                                ? duplicator.duplicate_expr(arr_t->m_dims[d].m_length) : nullptr;
                            desc_dims.push_back(al, dim);
                        }
                        ASR::ttype_t* desc_type = ASRUtils::TYPE(ASR::make_Array_t(
                            al, loc, ASRUtils::duplicate_type(al, arr_t->m_type),
                            desc_dims.p, desc_dims.size(),
                            ASR::array_physical_typeType::DescriptorArray,
                            arr_t->m_memory_space));
                        rhs = ASRUtils::EXPR(ASR::make_ArrayPhysicalCast_t(
                            al, loc, v_var, info.orig_phys_type,
                            ASR::array_physical_typeType::DescriptorArray,
                            desc_type, nullptr));
                    }
                    ASR::stmt_t* assign_stmt = b.Assignment(v_copy_var, rhs);

                    if (v->m_presence == ASR::presenceType::Optional) {
                        Vec<ASR::expr_t*> present_args;
                        present_args.reserve(al, 1);
                        present_args.push_back(al, v_var);
                        ASR::expr_t* is_present = ASRUtils::EXPR(
                            ASR::make_IntrinsicElementalFunction_t(
                                al, loc,
                                static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::Present),
                                present_args.p, present_args.size(), 0,
                                ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
                        new_body.push_back(al, b.If(is_present,
                            {alloc_stmt, assign_stmt}, {}));
                    } else {
                        new_body.push_back(al, alloc_stmt);
                        new_body.push_back(al, assign_stmt);
                    }
                }

                for (size_t i = 0; i < fn.n_body; i++) {
                    new_body.push_back(al, fn.m_body[i]);
                }
                fn.m_body = new_body.p;
                fn.n_body = new_body.size();
            }
        }

        // Recurse into nested functions.
        for (auto& item : fn.m_symtab->get_scope()) {
            if (ASR::is_a<ASR::Function_t>(*item.second)) {
                visit_Function(*ASR::down_cast<ASR::Function_t>(item.second));
            }
        }
    }
};

} // namespace

void pass_value_array_copy(Allocator &al, ASR::TranslationUnit_t &unit,
                           const PassOptions &/*pass_options*/) {
    ValueArrayCopyVisitor v(al);
    v.visit_TranslationUnit(unit);
}

} // namespace LCompilers
