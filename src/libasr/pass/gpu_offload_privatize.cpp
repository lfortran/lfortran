#include <algorithm>
#include <functional>
#include <map>
#include <set>
#include <string>
#include <utility>
#include <vector>

#include <libasr/asr.h>
#include <libasr/asr_utils.h>
#include <libasr/containers.h>
#include <libasr/pass/access_paths.h>
#include <libasr/pass/gpu_offload_collect.h>
#include <libasr/pass/gpu_offload_preflight.h>
#include <libasr/pass/gpu_offload_rewrite.h>
#include <libasr/pass/gpu_offload_visitor.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/pass/symbol_expr_substitution.h>

namespace LCompilers {

namespace {

using namespace AccessPaths;

// The BLOCK and ASSOCIATE constructs a loop body runs that belong to
// `scope`: those of the body itself, not those nested in one of them.
class GpuScopedConstructs
        : public ASRUtils::BlockBodyWalkVisitor<GpuScopedConstructs> {
public:
    explicit GpuScopedConstructs(SymbolTable *scope_) : scope(scope_) {}

    std::vector<ASR::symbol_t*> found;

    void visit_BlockCall(const ASR::BlockCall_t &x) {
        add(x.m_m);
        ASRUtils::BlockBodyWalkVisitor<GpuScopedConstructs>
            ::visit_BlockCall(x);
    }

    void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
        add(x.m_m);
        ASRUtils::BlockBodyWalkVisitor<GpuScopedConstructs>
            ::visit_AssociateBlockCall(x);
    }

private:
    SymbolTable *scope;

    void add(ASR::symbol_t *s) {
        if ((ASR::is_a<ASR::Block_t>(*s) ||
                    ASR::is_a<ASR::AssociateBlock_t>(*s)) &&
                scope->get_symbol(ASRUtils::symbol_name(s)) == s &&
                std::find(found.begin(), found.end(), s) == found.end()) {
            found.push_back(s);
        }
    }
};

// The variables the statements of a loop body name.
std::set<ASR::symbol_t*> gpu_body_names(const ParallelLoopNest &work) {
    std::set<ASR::symbol_t*> named;
    VarSymbolCollector c(named);
    for (size_t i = 0; i < work.n_body; i++) c.visit_stmt(*work.body[i]);
    return named;
}

class GpuAssociateFinder
        : public ASRUtils::BlockBodyWalkVisitor<GpuAssociateFinder> {
public:
    bool found = false;
    void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &) {
        found = true;
    }
};

} // namespace

bool gpu_associates_inlined(ASR::stmt_t **stmts, size_t n_stmts,
        bool in_block) {
    for (size_t i = 0; i < n_stmts; i++) {
        ASR::stmt_t *s = stmts[i];
        if (in_block && ASR::is_a<ASR::BlockCall_t>(*s) &&
                ASR::is_a<ASR::Block_t>(
                    *ASR::down_cast<ASR::BlockCall_t>(s)->m_m)) {
            ASR::Block_t *b = ASR::down_cast<ASR::Block_t>(
                ASR::down_cast<ASR::BlockCall_t>(s)->m_m);
            if (!gpu_associates_inlined(b->m_body, b->n_body, true)) {
                return false;
            }
            continue;
        }
        if (ASR::is_a<ASR::AssociateBlockCall_t>(*s) &&
                ASR::is_a<ASR::AssociateBlock_t>(
                    *ASR::down_cast<ASR::AssociateBlockCall_t>(s)->m_m)) {
            ASR::AssociateBlock_t *ab = ASR::down_cast<ASR::AssociateBlock_t>(
                ASR::down_cast<ASR::AssociateBlockCall_t>(s)->m_m);
            if (!gpu_associates_inlined(ab->m_body, ab->n_body, false)) {
                return false;
            }
            continue;
        }
        GpuAssociateFinder finder;
        finder.visit_stmt(*s);
        if (finder.found) return false;
    }
    return true;
}

bool gpu_private_element_type(ASR::ttype_t *elem) {
    return ASR::is_a<ASR::Integer_t>(*elem) || ASR::is_a<ASR::Real_t>(*elem)
        || ASR::is_a<ASR::Complex_t>(*elem)
        || ASR::is_a<ASR::Logical_t>(*elem);
}

GpuDeclineReason gpu_private_array_decline(const ASR::Variable_t &v,
        ASR::stmt_t **body, size_t n_body, SymbolTable *scope,
        const std::map<ASR::symbol_t*, ASR::expr_t*> &enclosing_assoc_map) {
    if (!gpu_private_element_type(ASRUtils::type_get_past_array(v.m_type))) {
        return GpuDeclineReason::LocalityElementType;
    }
    if (v.n_codims > 0) return GpuDeclineReason::LocalityCoarray;
    if (parallel_named_by_associates(
            const_cast<ASR::symbol_t*>(&v.base), scope,
            enclosing_assoc_map)) {
        return GpuDeclineReason::LocalityNamedByAssociate;
    }
    if (!gpu_associates_inlined(body, n_body, true)) {
        return GpuDeclineReason::LocalityAssociateNotInlined;
    }
    return GpuDeclineReason::None;
}

// An array of Private locality (the OMPPrivate clause of the canonical
// region, parallel_locality.h) has, in each iteration, a value of its own,
// undefined on entry, and the variable outside the loop is not affected by
// it. It becomes a local of the BLOCK around the body, with no analysis of
// the body. An array of FirstPrivate locality (OMPFirstPrivate) becomes one
// too, which each iteration first sets to the value of the array, so that
// it starts with the value on entry; the kernel then only reads the array.
// A scalar of Private locality is a kernel local instead (see
// visit_OMPRegion).
bool GpuOffloadVisitor::locality_spec_variables(
        const ASR::OMPRegion_t &region, ParallelLoopNest &work,
        const std::map<ASR::symbol_t*, ASR::expr_t*> &enclosing_assoc_map,
        std::vector<ASR::symbol_t*> &local,
        std::set<ASR::symbol_t*> &copied_in, GpuDecline &rejected) {
    std::set<ASR::symbol_t*> named = gpu_body_names(work);
    std::set<ASR::symbol_t*> indices;
    for (size_t d = 0; d < work.n_heads(); d++) {
        if (work.head(d).m_v && ASR::is_a<ASR::Var_t>(*work.head(d).m_v)) {
            indices.insert(ASR::down_cast<ASR::Var_t>(
                work.head(d).m_v)->m_v);
        }
    }
    for (size_t i = 0; i < region.n_clauses; i++) {
        ASR::expr_t **vars;
        size_t n_vars;
        bool first = ASR::is_a<ASR::OMPFirstPrivate_t>(*region.m_clauses[i]);
        if (ASR::is_a<ASR::OMPPrivate_t>(*region.m_clauses[i])) {
            vars = ASR::down_cast<ASR::OMPPrivate_t>(
                region.m_clauses[i])->m_vars;
            n_vars = ASR::down_cast<ASR::OMPPrivate_t>(
                region.m_clauses[i])->n_vars;
        } else if (first) {
            vars = ASR::down_cast<ASR::OMPFirstPrivate_t>(
                region.m_clauses[i])->m_vars;
            n_vars = ASR::down_cast<ASR::OMPFirstPrivate_t>(
                region.m_clauses[i])->n_vars;
        } else {
            continue;
        }
        for (size_t k = 0; k < n_vars; k++) {
            if (!ASR::is_a<ASR::Var_t>(*vars[k])) continue;
            ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(vars[k])->m_v;
            if (!ASR::is_a<ASR::Variable_t>(*sym) || !named.count(sym) ||
                    indices.count(sym) ||
                    !ASRUtils::is_array(ASRUtils::symbol_type(sym)) ||
                    std::find(local.begin(), local.end(), sym)
                        != local.end()) {
                continue;
            }
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
            ASR::ttype_t *elem = ASRUtils::type_get_past_array(v->m_type);
            GpuDeclineReason why = gpu_private_array_decline(*v, work.body,
                work.n_body, current_scope, enclosing_assoc_map);
            if (why == GpuDeclineReason::None) {
                local.push_back(sym);
                if (first) copied_in.insert(sym);
                continue;
            }
            // The locality pass asks the same question
            // (gpu_private_array_decline) and gives no array it cannot hold
            // a copy of a class of its own, so this is one the source gave
            // LOCAL locality. One buffer every thread shares would be a
            // race.
            rejected = GpuDecline(why, v->m_name);
            rejected.type_name = ASRUtils::type_to_str_fortran_symbol(
                elem, v->m_type_declaration, true);
            if (ASR::is_a<ASR::StructType_t>(*elem) &&
                    !ASR::down_cast<ASR::StructType_t>(elem)
                        ->m_is_unlimited_polymorphic) {
                rejected.type_name = (ASR::down_cast<ASR::StructType_t>(
                    elem)->m_is_cstruct ? "type(" : "class(")
                    + rejected.type_name + ")";
            }
            return false;
        }
    }
    return true;
}

// Locality is a correctness decision. Storage is assigned only after
// shared lowering has materialized the kernel's arrays.
bool GpuOffloadVisitor::privatize_iteration_arrays(
        const ASR::OMPRegion_t &region, ParallelLoopNest &work,
        const std::map<ASR::symbol_t*, ASR::expr_t*> &enclosing_assoc_map,
        Vec<ASR::stmt_t*> &private_shapes) {
    std::vector<ASR::symbol_t*> privatized;
    std::set<ASR::symbol_t*> copied_in;
    GpuDecline rejected;
    if (!locality_spec_variables(region, work, enclosing_assoc_map,
            privatized, copied_in, rejected)) {
        report_not_offloaded(region.base.base.loc, rejected);
        return false;
    }
    if (privatized.empty()) return true;
    std::sort(privatized.begin(), privatized.end(),
        [](ASR::symbol_t *a, ASR::symbol_t *b) {
            return std::string(ASRUtils::symbol_name(a))
                < std::string(ASRUtils::symbol_name(b));
        });

    Location loc = region.base.base.loc;
    SymbolTable *block_scope = al.make_new<SymbolTable>(current_scope);
    // The BLOCK and ASSOCIATE constructs of the body move into the new
    // BLOCK with it, so that a name they refer to resolves to the local.
    {
        GpuScopedConstructs constructs(current_scope);
        for (size_t i = 0; i < work.n_body; i++) {
            constructs.visit_stmt(*work.body[i]);
        }
        for (ASR::symbol_t *s : constructs.found) {
            std::string name = ASRUtils::symbol_name(s);
            if (ASR::is_a<ASR::Block_t>(*s)) {
                ASR::down_cast<ASR::Block_t>(s)->m_symtab->parent =
                    block_scope;
            } else {
                ASR::down_cast<ASR::AssociateBlock_t>(s)->m_symtab->parent =
                    block_scope;
            }
            current_scope->erase_symbol(name);
            block_scope->add_symbol(name, s);
        }
    }
    std::map<ASR::symbol_t*, ASR::expr_t*> local_of;
    for (ASR::symbol_t *sym : privatized) {
        ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
        // The bounds of the copy that are not constant are set below.
        ASR::ttype_t *type = ASRUtils::duplicate_type_mutable(al, v->m_type);
        ASRUtils::ASRBuilder b(al, v->base.base.loc);
        ASR::expr_t *source = ASRUtils::EXPR(
            ASR::make_Var_t(al, v->base.base.loc, sym));
        size_t n_dims = ASR::is_a<ASR::Array_t>(*type)
            ? ASR::down_cast<ASR::Array_t>(type)->n_dims : 0;
        for (size_t d = 0; d < n_dims; d++) {
            auto *array = ASR::down_cast<ASR::Array_t>(type);
            auto capture = [&](ASR::expr_t *&dimension, ASR::expr_t *value) {
                int64_t constant_value;
                if (dimension && ASRUtils::extract_value(
                        ASRUtils::expr_value(dimension), constant_value)) return;
                // Capture the array's existing shape, not the expression
                // used to declare it, whose operands may since have changed.
                ASR::expr_t *extent = b.Variable(current_scope,
                    current_scope->get_unique_name("__gpu_private_shape"),
                    ASRUtils::expr_type(value), ASR::intentType::Local);
                private_shapes.push_back(al, b.Assignment(extent, value));
                dimension = ASRUtils::EXPR(ASR::make_Var_t(al,
                    v->base.base.loc, ASR::down_cast<ASR::Var_t>(extent)->m_v));
            };
            // In the kind the device computes element offsets in, so that
            // the bounds of the local are those of the array.
            ASR::ttype_t *shape_type = index_type(loc);
            capture(array->m_dims[d].m_length,
                b.ArraySize(source, b.i32(d + 1), shape_type));
            capture(array->m_dims[d].m_start,
                ASRUtils::EXPR(ASR::make_ArrayBound_t(al, v->base.base.loc,
                    source, b.i32(d + 1), shape_type, ASR::arrayboundType::LBound,
                    nullptr)));
        }
        // The copy of a FirstPrivate array is set from the array, which
        // its name must not hide.
        std::string name = block_scope->get_unique_name(v->m_name);
        for (int k = 1; copied_in.count(sym)
                && block_scope->resolve_symbol(name) != nullptr; k++) {
            name = std::string(v->m_name) + std::to_string(k);
        }
        ASR::symbol_t *local = gpu_new_variable(al, v->base.base.loc,
            block_scope, name, ASR::intern_ttype_tree(al, type));
        local_of[sym] = ASRUtils::EXPR(ASR::make_Var_t(al,
            v->base.base.loc, local));
    }
    std::string block_name = current_scope->get_unique_name(
        "__gpu_iteration_scope");
    ASR::asr_t *block = ASR::make_Block_t(al, loc, block_scope,
        s2c(al, block_name), work.body, work.n_body);
    block_scope->asr_owner = block;
    ASR::symbol_t *block_sym = ASR::down_cast<ASR::symbol_t>(block);
    // The symbol owns all moved scopes, including bare ASSOCIATE bodies
    // that the statement visitor does not descend into.
    AssociateVarResolverVisitor redirect(al, local_of);
    redirect.visit_symbol(*block_sym);
    if (!copied_in.empty()) {
        // Each iteration starts its copy of a FirstPrivate array from the
        // array itself, which nothing else in the body names any more.
        ASR::Block_t *b = ASR::down_cast<ASR::Block_t>(block_sym);
        Vec<ASR::stmt_t*> entered;
        entered.reserve(al, b->n_body + copied_in.size());
        for (ASR::symbol_t *sym : privatized) {
            if (!copied_in.count(sym)) continue;
            entered.push_back(al, ASRUtils::STMT(ASR::make_Assignment_t(al,
                loc, ASRUtils::EXPR(ASR::make_Var_t(al, loc,
                    ASR::down_cast<ASR::Var_t>(local_of[sym])->m_v)),
                ASRUtils::EXPR(ASR::make_Var_t(al, loc, sym)), nullptr,
                false, false, false, false)));
        }
        for (size_t i = 0; i < b->n_body; i++) {
            entered.push_back(al, b->m_body[i]);
        }
        b->m_body = entered.p;
        b->n_body = entered.size();
    }
    current_scope->add_symbol(block_name, block_sym);
    kernel_blocks.push_back(block_sym);
    Vec<ASR::stmt_t*> body;
    body.reserve(al, 1);
    body.push_back(al, ASRUtils::STMT(ASR::make_BlockCall_t(al, loc, -1,
        block_sym)));
    work.set_body(body.p, body.n);
    return true;
}

} // namespace LCompilers
