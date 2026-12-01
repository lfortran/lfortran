#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/replace_where.h>
#include <libasr/pass/array_struct_temporary.h>
#include <libasr/pass/access_paths.h>
#include <libasr/pass/intrinsic_array_function_registry.h>

#include <map>
#include <set>
#include <vector>


namespace LCompilers {

/*
This ASR pass replaces where with do loops and array expression assignments.
The function `pass_replace_where` transforms the ASR tree in-place.

Converts:

    where(a > b)
        a = 2.0
    else where(a == 2.0)
        b = 3.0
    else where
        a = b * 2.0 / x * 3.0
    endwhere

to:

    do i = lbound(1, a), ubound(1, a)
        if (a(i) > b(i))
            a(i) = 2.0
        else if (a(i) == 2.0)
            b(i) = 3.0
        else
            a(i) = b(i) * 2.0 / x(i) * 3.0
        end if
    end do

*/

namespace {

// What each pointer associated just before a WHERE construct points to.
typedef std::map<ASR::symbol_t*, ASR::expr_t*> Pointees;

ASR::expr_t* get_past_pointee(ASR::expr_t* x, const Pointees& pointees) {
    x = ASRUtils::get_past_array_physical_cast(x);
    if( ASR::is_a<ASR::Var_t>(*x) ) {
        auto it = pointees.find(ASR::down_cast<ASR::Var_t>(x)->m_v);
        if( it != pointees.end() ) {
            return ASRUtils::get_past_array_physical_cast(it->second);
        }
    }
    return x;
}

class SymbolCollector: public ASR::BaseWalkVisitor<SymbolCollector> {
    public:
    std::set<ASR::symbol_t*> symbols;

    void visit_Var(const ASR::Var_t& x) {
        symbols.insert(x.m_v);
    }
};

// Adds the variables `x` changes to `changed`; false if `x` may associate a pointer.
bool collect_changed_variables(ASR::stmt_t* x, std::set<ASR::symbol_t*>& changed) {
    SymbolCollector collector;
    switch( x->type ) {
        case ASR::stmtType::Allocate: {
            ASR::Allocate_t* allocate = ASR::down_cast<ASR::Allocate_t>(x);
            for( size_t i = 0; i < allocate->n_args; i++ ) {
                collector.visit_expr(*allocate->m_args[i].m_a);
            }
            break;
        }
        case ASR::stmtType::ReAlloc: {
            ASR::ReAlloc_t* re_alloc = ASR::down_cast<ASR::ReAlloc_t>(x);
            for( size_t i = 0; i < re_alloc->n_args; i++ ) {
                collector.visit_expr(*re_alloc->m_args[i].m_a);
            }
            break;
        }
        case ASR::stmtType::ExplicitDeallocate:
        case ASR::stmtType::ImplicitDeallocate:
            collector.visit_stmt(*x);
            break;
        case ASR::stmtType::Assignment: {
            ASR::Assignment_t* assignment = ASR::down_cast<ASR::Assignment_t>(x);
            if( assignment->m_overloaded ||
                    ASRUtils::contains_function_reference(assignment->m_target) ||
                    ASRUtils::contains_function_reference(assignment->m_value) ) {
                return false;
            }
            collector.visit_expr(*assignment->m_target);
            break;
        }
        default:
            return false;
    }
    changed.insert(collector.symbols.begin(), collector.symbols.end());
    return true;
}

// The variable of a designator such as `a(1:3)` or `s%a`, or nullptr.
ASR::symbol_t* designator_root(ASR::expr_t* x, const Pointees& pointees) {
    while( true ) {
        x = get_past_pointee(x, pointees);
        switch( x->type ) {
            case ASR::exprType::Var:
                return ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(x)->m_v);
            case ASR::exprType::ArraySection:
                x = ASR::down_cast<ASR::ArraySection_t>(x)->m_v;
                break;
            case ASR::exprType::ArrayItem:
                x = ASR::down_cast<ASR::ArrayItem_t>(x)->m_v;
                break;
            case ASR::exprType::StructInstanceMember:
                x = ASR::down_cast<ASR::StructInstanceMember_t>(x)->m_v;
                break;
            default:
                return nullptr;
        }
    }
}

// Whether two different variables may share storage.
bool may_share_storage(ASR::symbol_t* a, ASR::symbol_t* b) {
    if( a == b ) {
        return false;
    }
    if( AccessPaths::is_pointer_variable(a) || AccessPaths::is_pointer_variable(b) ) {
        return true;
    }
    return !is_unaliased_variable(a) && !is_unaliased_variable(b);
}

// The arrays the statements of one block of a WHERE construct write.
struct BlockWrites {
    const Pointees& pointees;
    std::vector<ASR::expr_t*> targets;
    std::set<ASR::symbol_t*> roots;
    // Written through any element, by a statement other than an assignment.
    std::set<ASR::symbol_t*> any_element_roots;

    BlockWrites(const Pointees& pointees_): pointees(pointees_) {}

    bool may_share_storage_with(ASR::symbol_t* root) const {
        for( ASR::symbol_t* written: roots ) {
            if( may_share_storage(root, written) ) {
                return true;
            }
        }
        return false;
    }
};

class VariableCollector: public ASR::BaseWalkVisitor<VariableCollector> {
    public:
    BlockWrites& writes;

    VariableCollector(BlockWrites& writes_): writes(writes_) {}

    void visit_Var(const ASR::Var_t& x) {
        ASR::symbol_t* root = designator_root(
            const_cast<ASR::expr_t*>(&x.base), writes.pointees);
        writes.roots.insert(root);
        writes.any_element_roots.insert(root);
    }
};

void collect_writes(ASR::stmt_t** body, size_t n_body, BlockWrites& writes) {
    for( size_t i = 0; i < n_body; i++ ) {
        if( ASR::is_a<ASR::Assignment_t>(*body[i]) ) {
            ASR::expr_t* target = ASR::down_cast<ASR::Assignment_t>(body[i])->m_target;
            ASR::symbol_t* root = designator_root(target, writes.pointees);
            if( root ) {
                writes.targets.push_back(get_past_pointee(target, writes.pointees));
                writes.roots.insert(root);
                continue;
            }
        } else if( ASR::is_a<ASR::If_t>(*body[i]) ) {
            ASR::If_t* if_stmt = ASR::down_cast<ASR::If_t>(body[i]);
            collect_writes(if_stmt->m_body, if_stmt->n_body, writes);
            collect_writes(if_stmt->m_orelse, if_stmt->n_orelse, writes);
            continue;
        }
        VariableCollector collector(writes);
        collector.visit_stmt(*body[i]);
    }
}

// Finds a use of a written array other than element by element through a written designator.
class WrittenArrayFinder: public ASR::BaseWalkVisitor<WrittenArrayFinder> {
    private:
    const BlockWrites& writes;
    bool elementwise = true;

    void visit_children(const ASR::expr_t& x, bool children_elementwise) {
        bool elementwise_copy = elementwise;
        elementwise = elementwise && children_elementwise;
        ASR::BaseWalkVisitor<WrittenArrayFinder>::visit_expr(x);
        elementwise = elementwise_copy;
    }

    public:
    bool found = false;

    WrittenArrayFinder(const BlockWrites& writes_): writes(writes_) {
        visit_compile_time_value = false;
    }

    void visit_expr(const ASR::expr_t& x) {
        if( found ) {
            return;
        }
        ASR::expr_t* expr = const_cast<ASR::expr_t*>(&x);
        ASR::symbol_t* root = designator_root(expr, writes.pointees);
        if( root == nullptr ) {
            visit_children(x, ASRUtils::ElementwiseReduction::is_elementwise_operation_of(
                expr, [](ASR::expr_t*) { return true; }, true, true));
            return;
        }
        if( writes.may_share_storage_with(root) ||
                writes.any_element_roots.count(root) ) {
            found = true;
            return;
        }
        if( writes.roots.count(root) == 0 ) {
            visit_children(x, false);
            return;
        }
        if( !elementwise ) {
            found = true;
            return;
        }
        expr = get_past_pointee(expr, writes.pointees);
        for( ASR::expr_t* target: writes.targets ) {
            if( designator_root(target, writes.pointees) == root &&
                    !is_same_designator_as_target(expr, target) ) {
                found = true;
                return;
            }
        }
    }

    void visit_ttype(const ASR::ttype_t& /*x*/) {}
};

bool reads_other_elements(ASR::stmt_t** body, size_t n_body,
        const BlockWrites& writes) {
    WrittenArrayFinder finder(writes);
    for( size_t i = 0; i < n_body && !finder.found; i++ ) {
        finder.visit_stmt(*body[i]);
    }
    return finder.found;
}

} // namespace

class TransformWhereVisitor: public ASR::CallReplacerOnExpressionsVisitor<TransformWhereVisitor> {
    private:

    Allocator& al;
    Vec<ASR::stmt_t*> pass_result;
    Vec<ASR::stmt_t*>* parent_body;
    Pointees pointees;

    public:

    TransformWhereVisitor(Allocator& al_):
        al(al_), parent_body(nullptr) {
        pass_result.n = 0;
        pass_result.reserve(al, 0);
    }

    void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {
        Vec<ASR::stmt_t*> body;
        body.reserve(al, 1);
        for (size_t i = 0; i < n_body; i++) {
            pass_result.n = 0;
            pass_result.reserve(al, 1);
            Vec<ASR::stmt_t*>* parent_body_copy = parent_body;
            parent_body = &body;
            visit_stmt(*m_body[i]);
            parent_body = parent_body_copy;
            if( pass_result.size() > 0 ) {
                for (size_t j=0; j < pass_result.size(); j++) {
                    body.push_back(al, pass_result[j]);
                }
            } else {
                body.push_back(al, m_body[i]);
            }
        }
        m_body = body.p;
        n_body = body.size();
        pass_result.n = 0;
    }

    ASR::stmt_t* transform_Where_to_If(const ASR::Where_t& x) {
        Vec<ASR::stmt_t*> or_else_vec; or_else_vec.reserve(al, x.n_orelse);
        Vec<ASR::stmt_t*> body_vec; body_vec.reserve(al, x.n_body);
        for( size_t i = 0; i < x.n_body; i++ ) {
            if( ASR::is_a<ASR::Associate_t>(*x.m_body[i]) ) {
                LCOMPILERS_ASSERT(parent_body != nullptr);
                parent_body->push_back(al, x.m_body[i]);
            } else if( ASR::is_a<ASR::Where_t>(*x.m_body[i]) ) {
                ASR::stmt_t* body_stmt = transform_Where_to_If(
                    *ASR::down_cast<ASR::Where_t>(x.m_body[i]));
                body_vec.push_back(al, body_stmt);
            } else {
                body_vec.push_back(al, x.m_body[i]);
            }
        }
        for( size_t i = 0; i < x.n_orelse; i++ ) {
            if( ASR::is_a<ASR::Associate_t>(*x.m_orelse[i]) ) {
                LCOMPILERS_ASSERT(parent_body != nullptr);
                parent_body->push_back(al, x.m_orelse[i]);
            } else if( ASR::is_a<ASR::Where_t>(*x.m_orelse[i]) ) {
                ASR::stmt_t* or_else_stmt = transform_Where_to_If(
                    *ASR::down_cast<ASR::Where_t>(x.m_orelse[i]));
                or_else_vec.push_back(al, or_else_stmt);
            } else {
                or_else_vec.push_back(al, x.m_orelse[i]);
            }
        }

        return ASRUtils::STMT(ASR::make_If_t(al, x.base.base.loc, nullptr,
            x.m_test, body_vec.p, body_vec.size(), or_else_vec.p, or_else_vec.size()));
    }

    ASR::stmt_t* make_masked_if(ASR::expr_t* mask, ASR::stmt_t** body,
            size_t n_body, ASR::stmt_t** orelse, size_t n_orelse) {
        ASRUtils::ExprStmtDuplicator duplicator(al);
        return ASRUtils::STMT(ASR::make_If_t(al, mask->base.loc, nullptr,
            duplicator.duplicate_expr(mask), body, n_body, orelse, n_orelse));
    }

    static bool is_masked_if(ASR::stmt_t* x) {
        return ASR::is_a<ASR::If_t>(*x) && ASRUtils::is_array(ASRUtils::expr_type(
            ASR::down_cast<ASR::If_t>(x)->m_test));
    }

    // Statements that share one loop, or (not `masked`) one statement before the next loop.
    struct BlockPart {
        bool masked;
        Vec<ASR::stmt_t*> stmts;
    };

    std::vector<BlockPart> split_block(ASR::stmt_t** body, size_t n_body) {
        std::vector<BlockPart> parts;
        BlockPart current {true, {}};
        current.stmts.reserve(al, n_body);
        auto end_current = [&]() {
            if( current.stmts.size() > 0 ) {
                parts.push_back(current);
                current.stmts = Vec<ASR::stmt_t*>();
                current.stmts.reserve(al, 1);
            }
        };
        for( size_t i = 0; i < n_body; i++ ) {
            Vec<ASR::stmt_t*> inner;
            inner.reserve(al, 1);
            if( is_masked_if(body[i]) ) {
                split_where_blocks(ASR::down_cast<ASR::If_t>(body[i]), inner);
            }
            if( inner.size() <= 1 ) {
                current.stmts.push_back(al, body[i]);
                continue;
            }
            for( size_t j = 0; j < inner.size(); j++ ) {
                if( is_masked_if(inner[j]) ) {
                    current.stmts.push_back(al, inner[j]);
                    end_current();
                } else {
                    end_current();
                    BlockPart part {false, {}};
                    part.stmts.reserve(al, 1);
                    part.stmts.push_back(al, inner[j]);
                    parts.push_back(part);
                }
            }
        }
        end_current();
        return parts;
    }

    // Appends `x` to `out`, or one IF statement per block when one loop would give a wrong result.
    void split_where_blocks(ASR::If_t* x, Vec<ASR::stmt_t*>& out) {
        std::vector<BlockPart> body_parts = split_block(x->m_body, x->n_body);
        std::vector<BlockPart> orelse_parts = split_block(x->m_orelse, x->n_orelse);
        if( body_parts.size() <= 1 && orelse_parts.size() <= 1 ) {
            BlockWrites body_writes(pointees), orelse_writes(pointees);
            collect_writes(x->m_body, x->n_body, body_writes);
            collect_writes(x->m_orelse, x->n_orelse, orelse_writes);
            if( !reads_other_elements(x->m_orelse, x->n_orelse, body_writes) &&
                    !reads_other_elements(x->m_body, x->n_body, orelse_writes) ) {
                out.push_back(al, &x->base);
                return;
            }
        }

        ASR::expr_t* mask = x->m_test;
        BlockWrites all_writes(pointees);
        collect_writes(x->m_body, x->n_body, all_writes);
        collect_writes(x->m_orelse, x->n_orelse, all_writes);
        all_writes.any_element_roots = all_writes.roots;
        WrittenArrayFinder mask_finder(all_writes);
        mask_finder.visit_expr(*mask);
        // The mask is evaluated once, before the blocks.
        if( !ASRUtils::is_value_constant(ASRUtils::expr_value(mask)) &&
                (mask_finder.found || !ASR::is_a<ASR::Var_t>(
                    *ASRUtils::get_past_array_physical_cast(mask))) ) {
            mask = create_temporary_variable_for_array(al, x->m_test,
                current_scope, "_where_mask_");
            insert_allocate_stmt_for_array(al, mask, x->m_test, &out);
            out.push_back(al, ASRUtils::STMT(ASR::make_Assignment_t(al,
                x->m_test->base.loc, mask, x->m_test, nullptr, false, false,
                false, false)));
        }

        for( size_t k = 0; k < 2; k++ ) {
            for( BlockPart& part: k == 0 ? body_parts : orelse_parts ) {
                if( !part.masked ) {
                    out.push_back(al, part.stmts[0]);
                } else if( k == 0 ) {
                    out.push_back(al, make_masked_if(mask, part.stmts.p,
                        part.stmts.size(), nullptr, 0));
                } else {
                    out.push_back(al, make_masked_if(mask, nullptr, 0,
                        part.stmts.p, part.stmts.size()));
                }
            }
        }
    }

    void visit_Where(const ASR::Where_t& x) {
        ASR::stmt_t* if_stmt = transform_Where_to_If(x);
        pointees.clear();
        LCOMPILERS_ASSERT(parent_body != nullptr);
        // A pointer is resolved only if nothing after its association changes it or its target.
        std::set<ASR::symbol_t*> changed;
        for( size_t i = parent_body->size(); i > 0; i-- ) {
            ASR::stmt_t* stmt = (*parent_body)[i - 1];
            if( !ASR::is_a<ASR::Associate_t>(*stmt) ) {
                if( !collect_changed_variables(stmt, changed) ) {
                    break;
                }
                continue;
            }
            ASR::Associate_t* associate = ASR::down_cast<ASR::Associate_t>(stmt);
            if( !ASR::is_a<ASR::Var_t>(*associate->m_target) ) {
                break;
            }
            ASR::symbol_t* pointer = ASR::down_cast<ASR::Var_t>(
                associate->m_target)->m_v;
            SymbolCollector collector;
            collector.visit_expr(*associate->m_value);
            bool target_changed = false;
            for( ASR::symbol_t* sym: collector.symbols ) {
                target_changed = target_changed || changed.count(sym) > 0;
            }
            if( changed.count(pointer) == 0 && !target_changed ) {
                pointees.insert({pointer, associate->m_value});
            }
            changed.insert(pointer);
        }
        split_where_blocks(ASR::down_cast<ASR::If_t>(if_stmt), pass_result);
    }

};

void pass_replace_where(Allocator &al, ASR::TranslationUnit_t &unit,
                        const LCompilers::PassOptions& /*pass_options*/) {
    TransformWhereVisitor v(al);
    v.visit_TranslationUnit(unit);
}


} // namespace LCompilers
