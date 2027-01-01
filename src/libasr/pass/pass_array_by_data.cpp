#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/array_by_data.h>
#include <libasr/asr_builder.h>

#include <algorithm>
#include <vector>
#include <utility>
#include <deque>
#include <set>

/*
This ASR to ASR pass can be called whenever you want to avoid
using descriptors for passing arrays to functions/subroutines
in the backend. By default, it is currently being used by all
the backends (via pass manager). Backends like WASM which
do not support array descriptors always need this pass
to be called.

The possibility to avoid descriptors and pass array by data
to functions/subroutines is determined by ASRUtils::is_pass_array_by_data_possible
defined in asr_utils.h.

Advantages and dis-advantages of this pass are as follows,

Advantages:

* Avoiding array descriptors and just using simple data points leads to
easier handling in the backend.

* A lot of indirection to access dimensional information is also avoided
because it is already provided via extra variable arguments.

Dis-advantages:

* Requires access to all the code, as function interfaces have to be modified. Hence, not always possible.

* The arrays become contiguous, which most of the time is fine, but sometimes you might lose performance.

*/


namespace LCompilers {

// After duplicating a function body and its symbol table, BlockCall statements
// still reference the original Block symbols. This visitor remaps them to the
// corresponding duplicated Blocks in the new symbol table.
class BlockCallRemapper : public ASR::BaseWalkVisitor<BlockCallRemapper> {
    SymbolTable* new_symtab;
public:
    BlockCallRemapper(SymbolTable* new_symtab_) : new_symtab(new_symtab_) {}

    void visit_BlockCall(const ASR::BlockCall_t& x) {
        ASR::BlockCall_t& xx = const_cast<ASR::BlockCall_t&>(x);
        if (ASR::is_a<ASR::Block_t>(*xx.m_m)) {
            std::string block_name = ASR::down_cast<ASR::Block_t>(xx.m_m)->m_name;
            ASR::symbol_t* new_block = new_symtab->get_symbol(block_name);
            if (new_block) {
                xx.m_m = new_block;
            }
        }
    }

    void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t& x) {
        ASR::AssociateBlockCall_t& xx = const_cast<ASR::AssociateBlockCall_t&>(x);
        if (ASR::is_a<ASR::AssociateBlock_t>(*xx.m_m)) {
            std::string block_name = ASR::down_cast<ASR::AssociateBlock_t>(xx.m_m)->m_name;
            ASR::symbol_t* new_block = new_symtab->get_symbol(block_name);
            if (new_block) {
                xx.m_m = new_block;
            }
        }
    }

    void visit_FileRead(const ASR::FileRead_t& x) {
        ASR::FileRead_t& xx = const_cast<ASR::FileRead_t&>(x);
        if (xx.m_nml && ASR::is_a<ASR::Namelist_t>(*xx.m_nml)) {
            std::string nml_name = ASR::down_cast<ASR::Namelist_t>(xx.m_nml)->m_group_name;
            ASR::symbol_t* new_nml = new_symtab->get_symbol(nml_name);
            if (new_nml) {
                xx.m_nml = new_nml;
            }
        }
        ASR::BaseWalkVisitor<BlockCallRemapper>::visit_FileRead(x);
    }

    void visit_FileWrite(const ASR::FileWrite_t& x) {
        ASR::FileWrite_t& xx = const_cast<ASR::FileWrite_t&>(x);
        if (xx.m_nml && ASR::is_a<ASR::Namelist_t>(*xx.m_nml)) {
            std::string nml_name = ASR::down_cast<ASR::Namelist_t>(xx.m_nml)->m_group_name;
            ASR::symbol_t* new_nml = new_symtab->get_symbol(nml_name);
            if (new_nml) {
                xx.m_nml = new_nml;
            }
        }
    }
};

static void remap_block_calls(Vec<ASR::stmt_t*>& body,
        SymbolTable* /*old_symtab*/, SymbolTable* new_symtab) {
    BlockCallRemapper remapper(new_symtab);
    for (size_t i = 0; i < body.size(); i++) {
        remapper.visit_stmt(*body[i]);
    }
}

// Whether `x`, a BLOCK in it or a procedure it contains has a variable
// that keeps its value between calls: one with the SAVE attribute, explicit
// (also a bare SAVE statement) or implied by an initializer or a DATA
// statement, or a threadprivate one. The frame slots that nested_vars gives
// a host for the procedure values it makes do not count: they are not
// state of the program, each body binds them to its own frames, and a unit
// that reads the procedure from a module file does not see them.
static bool has_saved_state(ASR::Function_t* x) {
    std::vector<SymbolTable*> scopes{x->m_symtab};
    for (size_t i = 0; i < scopes.size(); i++) {
        for (auto& item : scopes[i]->get_scope()) {
            ASR::symbol_t* sym = item.second;
            if (ASR::is_a<ASR::Variable_t>(*sym)) {
                ASR::storage_typeType storage =
                    ASR::down_cast<ASR::Variable_t>(sym)->m_storage;
                if ((storage == ASR::storage_typeType::Save ||
                        storage == ASR::storage_typeType::Threadprivate) &&
                        !ASRUtils::is_frame_slot(*ASR::down_cast<ASR::Variable_t>(sym))) {
                    return true;
                }
            } else if (ASR::is_a<ASR::Block_t>(*sym) ||
                    ASR::is_a<ASR::AssociateBlock_t>(*sym) ||
                    ASR::is_a<ASR::Function_t>(*sym)) {
                scopes.push_back(ASRUtils::symbol_symtab(sym));
            }
        }
    }
    return false;
}

/*
The by-data copy of a procedure is a private optimization, never a
contract. The procedure's own name always stays its complete entry, with
the descriptor ABI. Only a direct call that sees the definition (in the same
translation unit, or of a module procedure, whose callers apply this same
test to the same module) calls the copy. Calls through an interface body,
a procedure pointer or a dummy procedure, and references to the procedure
as a value, use the procedure itself.

So the copy may exist only where having two bodies cannot be observed: a
procedure with saved state is not copied, because each body would have its
own. An ENTRY is a procedure of its own that calls the procedure holding
the shared body and its state, so this test applies to that one. An
interface body has no definition to copy.
*/
static bool may_copy(ASR::Function_t* x) {
    // When a separately-compiled procedure's body was stripped, we cannot
    // inspect it for saved state or body-dependent eligibility (e.g. reshape),
    // so callers must target its original descriptor-ABI entry point (which
    // separate compilation always retains).
    if (ASRUtils::is_defined_elsewhere(*x) && x->n_body == 0) {
        return false;
    }
    return ASRUtils::get_FunctionType(x)->m_deftype ==
            ASR::deftypeType::Implementation && !has_saved_state(x);
}

/*
A device procedure is transformed in place (see proc2inplace below), so a
dummy it takes by data is taken that way from every caller, and addressed
as contiguous. A caller that cannot redirect a call to a copy has no
other way to hand such a dummy an array whose elements need not be
adjacent: an array pointer, such as the name an earlier pass binds to a
section it hands to a routine (`matmul(w(1:n, 1:m, l), x)`), or a dummy
of a device procedure that keeps its descriptor. Such a dummy keeps its
descriptor instead, and the device code generators hand it the strides
of its actual argument. On the host a call with a pointer actual keeps
calling the procedure that takes descriptors, as can_edit_call decides.
*/
class DeviceDescriptorDummies : public ASR::BaseWalkVisitor<DeviceDescriptorDummies>
{
    public:

        // A device procedure and the index of an array dummy that keeps
        // its descriptor.
        std::set<std::pair<ASR::symbol_t*, size_t>> kept;

        void collect(ASR::TranslationUnit_t &unit) {
            do {
                changed = false;
                visit_TranslationUnit(unit);
            } while( changed );
        }

        void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
            visit_call(x.m_name, x.m_args, x.n_args);
            ASR::BaseWalkVisitor<DeviceDescriptorDummies>::visit_SubroutineCall(x);
        }

        void visit_FunctionCall(const ASR::FunctionCall_t &x) {
            visit_call(x.m_name, x.m_args, x.n_args);
            ASR::BaseWalkVisitor<DeviceDescriptorDummies>::visit_FunctionCall(x);
        }

    private:

        bool changed = false;

        void visit_call(ASR::symbol_t *name, ASR::call_arg_t *args,
                size_t n_args) {
            ASR::symbol_t *fn = ASRUtils::symbol_get_past_external(name);
            if( !ASRUtils::runs_on_device(fn) ) {
                return;
            }
            for( size_t i = 0; i < n_args; i++ ) {
                if( args[i].m_value && may_be_strided(args[i].m_value) &&
                    kept.insert({fn, i}).second ) {
                    changed = true;
                }
            }
        }

        bool may_be_strided(ASR::expr_t *e) {
            e = ASRUtils::get_past_array_physical_cast(e);
            if( !ASR::is_a<ASR::Var_t>(*e) ||
                !ASRUtils::is_array(ASRUtils::expr_type(e)) ) {
                return false;
            }
            ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(e)->m_v);
            if( !ASR::is_a<ASR::Variable_t>(*sym) ) {
                return false;
            }
            if( ASRUtils::is_pointer(ASR::down_cast<ASR::Variable_t>(sym)->m_type) ) {
                return true;
            }
            ASR::asr_t *owner = ASRUtils::symbol_parent_symtab(sym)->asr_owner;
            if( !owner || !ASR::is_a<ASR::symbol_t>(*owner) ) {
                return false;
            }
            ASR::symbol_t *owner_sym = ASR::down_cast<ASR::symbol_t>(owner);
            if( !ASRUtils::runs_on_device(owner_sym) ) {
                return false;
            }
            ASR::Function_t *owner_fn = ASR::down_cast<ASR::Function_t>(owner_sym);
            for( size_t i = 0; i < owner_fn->n_args; i++ ) {
                if( ASR::is_a<ASR::Var_t>(*owner_fn->m_args[i]) &&
                    ASR::down_cast<ASR::Var_t>(owner_fn->m_args[i])->m_v == sym ) {
                    return kept.count({owner_sym, i}) > 0;
                }
            }
            return false;
        }
};

/*
The following visitor converts function/subroutines (a.k.a procedures)
with array arguments having empty dimensions to arrays having dimensional
information available from function arguments. See example below,

    subroutine f(array1, array2)
        integer, intent(in) :: array1(:)
        integer, intent(out) :: array2(:)
    end subroutine

gets converted to,

    subroutine f_array1_array2(array1, m1, n1, array2, m2, n2)
        integer, intent(in) :: m1, m2, n1, n2
        integer, intent(in) :: array1(m1:n1)
        integer, intent(out) :: array2(m2:n2)
    end subroutine
 */
class PassArrayByDataProcedureVisitor : public PassUtils::PassVisitor<PassArrayByDataProcedureVisitor>
{
    private:

        ASRUtils::ExprStmtDuplicator node_duplicator;
        const LCompilers::PassOptions& pass_options;

    public:

        std::map< ASR::symbol_t*, std::pair<ASR::symbol_t*, std::vector<size_t>> > proc2newproc;
        // A procedure transformed in place rather than specialised into a
        // copy, and the argument list it had before the extents were added.
        // A call site is still written against that list, so it is what the
        // call site has to be matched against.
        struct InPlaceProcedure {
            std::vector<size_t> indices;
            ASR::expr_t** args;
            size_t n_args;
        };
        // A device procedure is transformed in place because there is no
        // caller to redirect to a copy: a kernel is only ever named by a
        // launch statement, and a routine it calls is reachable from nowhere
        // but the device code.
        std::map< ASR::symbol_t*, InPlaceProcedure > proc2inplace;
        // The array dummies of device procedures that keep their
        // descriptor (see DeviceDescriptorDummies).
        std::set<std::pair<ASR::symbol_t*, size_t>> device_descriptor_dummies;

        PassArrayByDataProcedureVisitor(Allocator& al_, const LCompilers::PassOptions& pass_options_) :
        PassVisitor(al_, nullptr), node_duplicator(al_), pass_options(pass_options_)
        {}

        int get_index_kind() const {
            return pass_options.descriptor_index_64 ? 8 : 4;
        }

        ASR::symbol_t* insert_new_procedure(ASR::Function_t* x, std::vector<size_t>& indices) {
            Vec<ASR::stmt_t*> new_body;
            new_body.reserve(al, x->n_body);
            node_duplicator.allow_procedure_calls = true;
            node_duplicator.allow_reshape = false;
            for( size_t i = 0; i < x->n_body; i++ ) {
                node_duplicator.success = true;
                ASR::stmt_t* new_stmt = node_duplicator.duplicate_stmt(x->m_body[i]);
                if( !node_duplicator.success ) {
                    return nullptr;
                }
                new_body.push_back(al, new_stmt);
            }

            node_duplicator.allow_procedure_calls = true;
            // The copy is declared beside the original, which is not in the
            // scope being visited if it is declared in a BLOCK construct.
            SymbolTable* parent_scope = x->m_symtab->parent;
            SymbolTable* new_symtab = al.make_new<SymbolTable>(parent_scope);
            ASRUtils::SymbolDuplicator symbol_duplicator(al);
            // first duplicate the external symbols
            // so they can be referenced by derived_type
            for( auto& item: x->m_symtab->get_scope() ) {
                if (ASR::is_a<ASR::ExternalSymbol_t>(*item.second)) {
                    symbol_duplicator.duplicate_symbol(item.second, new_symtab);
                }
            }
            symbol_duplicator.duplicate_SymbolTable(x->m_symtab, new_symtab);
            // The duplicated body's BlockCall statements still reference
            // Block symbols in the original symtab. Remap them to the
            // corresponding duplicated Blocks in new_symtab.
            remap_block_calls(new_body, x->m_symtab, new_symtab);

            Vec<ASR::expr_t*> new_args;
            std::string suffix = "";
            new_args.reserve(al, x->n_args);
            ASR::expr_t* return_var = nullptr;
            for( size_t i = 0; i < x->n_args + 1; i++ ) {
                ASR::Variable_t* arg = nullptr;
                ASR::Function_t* arg_func = nullptr;
                if( i < x->n_args ) {
                    if (ASR::is_a<ASR::Var_t>(*(x->m_args[i]))) {
                        ASR::Var_t* x_arg = ASR::down_cast<ASR::Var_t>(x->m_args[i]);
                        if (ASR::is_a<ASR::Function_t>(*(x_arg->m_v))) {
                            arg_func = ASR::down_cast<ASR::Function_t>(x_arg->m_v);
                        } else {
                            arg = ASRUtils::EXPR2VAR(x->m_args[i]);
                        }
                    }
                } else if( x->m_return_var ) {
                    arg = ASRUtils::EXPR2VAR(x->m_return_var);
                } else {
                    break ;
                }
                if( std::find(indices.begin(), indices.end(), i) != indices.end() ) {
                    if( arg_func ) {
                        suffix += "_" + ASRUtils::type_to_str_fortran_expr(arg_func->m_function_signature, 
                            ASRUtils::get_expr_from_sym(al, &arg_func->base));
                    } else {
                        suffix += "_" + ASRUtils::type_to_str_fortran_symbol(arg->m_type, 
                            arg->m_type_declaration);
                    }
                    suffix += "_" + std::to_string(i);
                }
                ASR::expr_t* new_arg;
                if (arg_func) {
                    new_arg = ASRUtils::EXPR(ASR::make_Var_t(al,
                                        arg_func->base.base.loc, new_symtab->get_symbol(
                                                        std::string(arg_func->m_name))));
                } else {
                    new_arg = ASRUtils::EXPR(ASR::make_Var_t(al,
                                        arg->base.base.loc, new_symtab->get_symbol(
                                                        std::string(arg->m_name))));
                }
                if( i < x->n_args ) {
                    new_args.push_back(al, new_arg);
                } else {
                    return_var = new_arg;
                }
            }
            ASR::symbol_t* new_symbol = nullptr;
            suffix = to_lower(suffix);
            for( size_t suffixi = 0; suffixi < suffix.size(); suffixi++ ) {
                if( !((suffix[suffixi] >= 'a' && suffix[suffixi] <= 'z') ||
                    (suffix[suffixi] >= '0' && suffix[suffixi] <= '9')) ) {
                    suffix[suffixi] = '_';
                }
            }
            std::string new_name = std::string(x->m_name) + suffix;
            // In interactive mode the global symbol table persists across
            // evaluations and the pass may run multiple times. If the
            // generated procedure already exists in the current scope from
            // a previous run, skip re-processing this function (which would
            // trip add_symbol's uniqueness assertion). Call sites in the
            // freshly translated AST will be rewritten by the call-site
            // replacer using existing proc2newproc state populated below
            // for newly inserted procedures only.
            if (ASR::symbol_t* existing = parent_scope->get_symbol(new_name)) {
                // The specialisation is already there: either an earlier run
                // of this pass in the same interactive session made it, or an
                // earlier cell did (and the JIT already holds its definition).
                // Map to it, so that this cell's call sites are rewritten to
                // the procedure that actually exists.
                proc2newproc[(ASR::symbol_t*) x] = std::make_pair(existing, indices);
                return nullptr;
            }
            if( ASR::is_a<ASR::Function_t>( *((ASR::symbol_t*) x) ) ) {
                ASR::FunctionType_t* x_func_type = ASRUtils::get_FunctionType(x);
                std::string new_bindc_name = "";
                if( x_func_type->m_bindc_name ) {
                    new_bindc_name = std::string(x_func_type->m_bindc_name) + suffix;
                }
                ASR::asr_t* new_subrout = ASRUtils::make_Function_t_util(al, x->base.base.loc,
                    new_symtab, s2c(al, new_name), x->m_dependencies, x->n_dependencies,
                    new_args.p, new_args.size(),  new_body.p, new_body.size(),
                    return_var, x_func_type->m_abi, x->m_access, x_func_type->m_deftype,
                    s2c(al, new_bindc_name), x_func_type->m_elemental,
                    x_func_type->m_pure, x_func_type->m_module, x_func_type->m_inline,
                    x_func_type->m_static,
                    x_func_type->m_restrictions, x_func_type->n_restrictions, false, false, false);
                new_symbol = ASR::down_cast<ASR::symbol_t>(new_subrout);
            }
            parent_scope->add_symbol(new_name, new_symbol);
            proc2newproc[(ASR::symbol_t*) x] = std::make_pair(new_symbol, indices);
            return new_symbol;
        }

        void edit_procedure_args(ASR::Function_t* x, std::vector<size_t>& indices) {
            SymbolTable* enclosing_scope = x->m_symtab->parent;
            Vec<ASR::expr_t*> new_args;
            new_args.reserve(al, x->n_args);
            for( size_t i = 0; i < x->n_args; i++ ) {
                new_args.push_back(al, x->m_args[i]);
                if( std::find(indices.begin(), indices.end(), i) !=
                    indices.end() ) {
                    ASR::Variable_t* arg = ASRUtils::EXPR2VAR(x->m_args[i]);
                    ASR::dimension_t* dims = nullptr;
                    int n_dims = checked_integer_cast<int>(ASRUtils::extract_dimensions_from_ttype(arg->m_type, dims));

                    // Check if this is an assumed-size array (UnboundedPointerArray)
                    // If so, don't add dimension variables - keep dimensions as-is
                    ASR::array_physical_typeType phys_type = ASRUtils::extract_physical_type(arg->m_type);
                    if (phys_type == ASR::array_physical_typeType::UnboundedPointerArray) {
                        // Don't modify assumed-size arrays - they don't pass dimension info
                        continue;
                    }

                    Vec<ASR::expr_t*> dim_variables;
                    std::string arg_name = std::string(arg->m_name);
                    int index_kind = get_index_kind();
                    PassUtils::create_vars(dim_variables, n_dims, arg->base.base.loc, al,
                                            x->m_symtab, arg_name, ASR::intentType::In, arg->m_presence, index_kind);
                    Vec<ASR::dimension_t> new_dims;
                    new_dims.reserve(al, n_dims);
                    ASRUtils::ASRBuilder builder(al, arg->base.base.loc);
                    for( int j = 0, k = 0; j < n_dims; j++ ) {
                        ASR::dimension_t new_dim;
                        new_dim.loc = dims[j].loc;
                        if (dims[j].m_start) {
                            new_dim.m_start = dims[j].m_start;
                        } else {
                            new_dim.m_start = builder.i_idx(1, index_kind);
                        }
                        new_dim.m_length = dim_variables[k];
                        new_dims.push_back(al, new_dim);
                        k += 1;
                    }
                    ASR::ttype_t* new_type = ASRUtils::duplicate_type(al, arg->m_type, &new_dims);
                    arg->m_type = new_type;
                    for( int k = 0; k < n_dims; k++ ) {
                        new_args.push_back(al, dim_variables[k]);
                    }
                }
            }

            ASR::FunctionType_t* func_type = ASRUtils::get_FunctionType(*x);
            x->m_function_signature = ASRUtils::TYPE(ASRUtils::make_FunctionType_t_util(
                al, func_type->base.base.loc, new_args.p, new_args.size(), x->m_return_var, func_type, enclosing_scope));
            x->m_args = new_args.p;
            x->n_args = new_args.size();
        }


        template <typename T>
        bool visit_SymbolContainingFunctions(const T& x,
            std::deque<ASR::Function_t*>& pass_array_by_data_functions) {
            T& xx = const_cast<T&>(x);
            current_scope = xx.m_symtab;
            // Including the procedures declared in the BLOCK constructs
            ASRUtils::for_each_symbol_in_scope_and_constructs(xx.m_symtab, [&](ASR::symbol_t* sym) {
                if( ASR::is_a<ASR::Function_t>(*sym) ) {
                    ASR::Function_t* subrout = ASR::down_cast<ASR::Function_t>(sym);
                    std::vector<size_t> arg_indices;
                    if( ASRUtils::runs_on_device(*subrout) ) {
                        // Device code is emitted as Metal/CUDA source, where
                        // an array argument is a bare pointer that carries no
                        // extents, so it needs them as explicit arguments.
                        // Transform it in place; a specialised copy would be
                        // pointless because the only reference to it is
                        // inside the device code.
                        pass_array_by_data_functions.push_back(subrout);
                        if( ASRUtils::is_pass_array_by_data_possible(subrout, arg_indices) ) {
                            arg_indices.erase(std::remove_if(arg_indices.begin(),
                                arg_indices.end(), [&](size_t i) {
                                    return device_descriptor_dummies.count(
                                        {sym, i}) > 0;
                                }), arg_indices.end());
                        }
                        if( !arg_indices.empty() ) {
                            proc2inplace[sym] = {arg_indices,
                                subrout->m_args, subrout->n_args};
                            edit_procedure_args(subrout, arg_indices);
                        }
                        return;
                    }
                    pass_array_by_data_functions.push_back(subrout);
                    if( may_copy(subrout) &&
                            ASRUtils::is_pass_array_by_data_possible(subrout, arg_indices) ) {
                        ASR::symbol_t* new_sym = insert_new_procedure(subrout, arg_indices);
                        if( new_sym != nullptr ) {
                            ASR::Function_t* new_subrout = ASR::down_cast<ASR::Function_t>(new_sym);
                            edit_procedure_args(new_subrout, arg_indices);
                        }
                    }
                }
            });
            return pass_array_by_data_functions.size() > 0;
        }

        #define bfs_visit_SymbolContainingFunctions() std::deque<ASR::Function_t*> pass_array_by_data_functions;    \
            visit_SymbolContainingFunctions(x, pass_array_by_data_functions);    \
            while( pass_array_by_data_functions.size() > 0 ) {    \
                ASR::Function_t* function = pass_array_by_data_functions.front();    \
                pass_array_by_data_functions.pop_front();    \
                visit_SymbolContainingFunctions(*function, pass_array_by_data_functions);    \
            }    \

        void visit_TranslationUnit(const ASR::TranslationUnit_t& x) {
            // In interactive mode each cell is a TranslationUnit chained to
            // the previous one, so earlier cells' symbols live in ancestor
            // scopes. Their procedures were specialised when their own cell
            // was compiled; specialise them here too so that calls from this
            // cell resolve to the procedures the JIT already holds. The
            // generated names are derived from the signature, so they come
            // out the same as they did then.
            for (SymbolTable* s = x.m_symtab->parent; s != nullptr; s = s->parent) {
                if( !ASRUtils::is_tu_scope(s) ) continue;
                // The earlier cell's own procedures and the ones nested
                // in them, as that cell specialised them.
                const ASR::TranslationUnit_t& tu =
                    *ASR::down_cast2<ASR::TranslationUnit_t>(s->asr_owner);
                std::deque<ASR::Function_t*> functions;
                visit_SymbolContainingFunctions(tu, functions);
                while( functions.size() > 0 ) {
                    ASR::Function_t* function = functions.front();
                    functions.pop_front();
                    visit_SymbolContainingFunctions(*function, functions);
                }
                for (auto &a : s->get_scope()) {
                    if( ASR::is_a<ASR::Module_t>(*a.second) ) {
                        this->visit_symbol(*a.second);
                    }
                }
            }

            // Visit functions in global scope first
            bfs_visit_SymbolContainingFunctions();

            // Visit Module so that all functions in it are updated
            for (auto &a : x.m_symtab->get_scope()) {
                if( ASR::is_a<ASR::Module_t>(*a.second) ) {
                    this->visit_symbol(*a.second);
                }
            }

            // Visit the program
            for (auto &a : x.m_symtab->get_scope()) {
                if( ASR::is_a<ASR::Program_t>(*a.second) ) {
                    this->visit_symbol(*a.second);
                }
            }
        }

        void visit_Program(const ASR::Program_t& x) {
            bfs_visit_SymbolContainingFunctions()
        }

        void visit_Module(const ASR::Module_t& x) {
            // Do not visit intrinsic modules
            if( x.m_intrinsic ) {
                return ;
            }

            bfs_visit_SymbolContainingFunctions()
        }
};

#define edit_symbol_reference(attr) ASR::symbol_t* x_sym = xx.m_##attr;    \
    SymbolTable* x_sym_symtab = ASRUtils::symbol_parent_symtab(x_sym);    \
    if( x_sym_symtab->get_counter() != current_scope->get_counter() &&    \
        !ASRUtils::is_parent(x_sym_symtab, current_scope) ) {    \
        std::string x_sym_name = std::string(ASRUtils::symbol_name(x_sym));    \
        xx.m_##attr = current_scope->resolve_symbol(x_sym_name);    \
        LCOMPILERS_ASSERT(xx.m_##attr != nullptr);    \
    }    \

#define edit_symbol_pointer(attr) ASR::symbol_t* x_sym = x->m_##attr;    \
    SymbolTable* x_sym_symtab = ASRUtils::symbol_parent_symtab(x_sym);    \
    if( x_sym_symtab->get_counter() != current_scope->get_counter() &&    \
        !ASRUtils::is_parent(x_sym_symtab, current_scope) ) {    \
        std::string x_sym_name = std::string(ASRUtils::symbol_name(x_sym));    \
        x->m_##attr = current_scope->resolve_symbol(x_sym_name);    \
        LCOMPILERS_ASSERT(x->m_##attr != nullptr);    \
    }    \

class EditProcedureReplacer: public ASR::BaseExprReplacer<EditProcedureReplacer> {

    public:

    PassArrayByDataProcedureVisitor& v;
    SymbolTable* current_scope;

    EditProcedureReplacer(PassArrayByDataProcedureVisitor& v_):
     v(v_), current_scope(nullptr) {}

    // A copied body names the symbols of the original; name those of the
    // copy instead. Follow the symbol's scope path: a name lookup from the
    // current scope binds a dummy to a nested declaration of the same name,
    // such as the associate name of SELECT TYPE. A procedure named as a
    // value (an actual argument or a pointer target) stays the procedure,
    // never its by-data copy.
    void replace_Var(ASR::Var_t* x) {
        ASR::symbol_t* copied = symbol_in_copy(x->m_v);
        if (copied != x->m_v) {
            x->m_v = copied;
            return;
        }
        edit_symbol_pointer(v)
    }

    void replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t* x) {
        ASR::BaseExprReplacer<EditProcedureReplacer>::replace_ArrayPhysicalCast(x);
        // TODO: Allow for DescriptorArray to DescriptorArray physical cast for allocatables
        // later on
        x->m_old = ASRUtils::extract_physical_type(ASRUtils::expr_type(x->m_arg));
        if( (x->m_old == x->m_new &&
             x->m_old != ASR::array_physical_typeType::DescriptorArray) ||
            (x->m_old == x->m_new && x->m_old == ASR::array_physical_typeType::DescriptorArray &&
            (ASR::is_a<ASR::Allocatable_t>(*ASRUtils::expr_type(x->m_arg)) ||
             ASR::is_a<ASR::Pointer_t>(*ASRUtils::expr_type(x->m_arg))) &&
            ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(x->m_arg)) ==
            ASRUtils::extract_n_dims_from_ttype(x->m_type))) {
            *current_expr = x->m_arg;
        } else if (x->m_old == ASR::array_physical_typeType::AssumedRankArray &&
                   !ASRUtils::is_array(x->m_type)) {
            // rank(0): AssumedRankArray → scalar, nothing to update
        } else {
            ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(ASRUtils::type_get_past_pointer(
                  ASRUtils::type_get_past_allocatable(x->m_type)));
            // A cast to a data pointer carries no descriptor, so empty target
            // extents stay empty: they describe a dummy that declares no
            // extent (`a(*)`, or an assumed-shape dummy that this pass replaces
            // by a data pointer) and must not become the actual argument's
            // extents, which the call-site size check would then mistake for
            // the dummy's shape. A descriptor or fixed-size target does need
            // them to be built.
            bool target_needs_extents =
                x->m_new == ASR::array_physical_typeType::DescriptorArray ||
                x->m_new == ASR::array_physical_typeType::FixedSizeArray;
            if (target_needs_extents &&
                    ASRUtils::is_dimension_empty(arr->m_dims, arr->n_dims) && !(x->m_old == ASR::array_physical_typeType::AssumedRankArray)) {
                ASR::Array_t* src_arr = ASR::down_cast<ASR::Array_t>(
                    ASRUtils::type_get_past_allocatable(ASRUtils::type_get_past_pointer(
                        ASRUtils::expr_type(x->m_arg))));
                // Don't replace dims when the target has more dimensions than
                // the source (e.g., assumed-rank target with 15 empty dims).
                if (arr->n_dims <= src_arr->n_dims) {
                    ASR::dimension_t* dims = ASRUtils::duplicate_dimensions(
                        v.al, src_arr->m_dims, src_arr->n_dims);
                    size_t n_dims = src_arr->n_dims;
                    x->m_type = ASRUtils::with_changed<ASR::Array_t>(v.al,
                        x->m_type, [&](ASR::Array_t &a) {
                            a.m_dims = dims;
                            a.n_dims = n_dims;
                        });
                }
            }
        }
    }

    void replace_ComplexRe(ASR::ComplexRe_t* x) {
        ASR::BaseExprReplacer<EditProcedureReplacer>::replace_ComplexRe(x);
        PassUtils::restore_complex_part_array_descriptor(v.al, x);
    }

    void replace_ComplexIm(ASR::ComplexIm_t* x) {
        ASR::BaseExprReplacer<EditProcedureReplacer>::replace_ComplexIm(x);
        PassUtils::restore_complex_part_array_descriptor(v.al, x);
    }

    void replace_FunctionCall(ASR::FunctionCall_t* x) {
        edit_symbol_pointer(name)
        edit_original_name(x->m_original_name);
        ASR::BaseExprReplacer<EditProcedureReplacer>::replace_FunctionCall(x);
    }

    // A call through a call-site interface names the procedure it calls
    // as its original name; in the copy that is the copied procedure.
    void edit_original_name(ASR::symbol_t*& original_name) {
        if (original_name == nullptr) {
            return;
        }
        SymbolTable* symtab = ASRUtils::symbol_parent_symtab(original_name);
        if (symtab->get_counter() != current_scope->get_counter() &&
                !ASRUtils::is_parent(symtab, current_scope)) {
            ASR::symbol_t* resolved = current_scope->resolve_symbol(
                ASRUtils::symbol_name(original_name));
            if (resolved != nullptr) {
                original_name = resolved;
            }
        }
    }

    // The duplicated body of a copied procedure still names the symbols
    // declared in the original: the ExternalSymbols of its scope and the
    // components and types declared in it. Return the symbol of the copy
    // that has the same path of names from the procedure down to `sym`. A
    // symbol not declared in a copied procedure is returned unchanged.
    ASR::symbol_t* symbol_in_copy(ASR::symbol_t* sym) {
        std::vector<std::string> path;
        SymbolTable* scope = nullptr;
        for (ASR::symbol_t* s = sym; scope == nullptr; ) {
            path.push_back(ASRUtils::symbol_name(s));
            SymbolTable* parent = ASRUtils::symbol_parent_symtab(s);
            if (parent == nullptr || parent->asr_owner == nullptr ||
                    !ASR::is_a<ASR::symbol_t>(*parent->asr_owner)) {
                return sym;
            }
            s = ASR::down_cast<ASR::symbol_t>(parent->asr_owner);
            auto it = v.proc2newproc.find(s);
            if (it != v.proc2newproc.end()) {
                scope = ASRUtils::symbol_symtab(it->second.first);
                if (scope == nullptr || (scope != current_scope &&
                        !ASRUtils::is_parent(scope, current_scope))) {
                    return sym;
                }
            }
        }
        for (size_t i = path.size(); i > 0; i--) {
            ASR::symbol_t* resolved = scope->get_symbol(path[i - 1]);
            if (resolved == nullptr) {
                return sym;
            }
            if (i == 1) {
                return resolved;
            }
            scope = ASRUtils::symbol_symtab(resolved);
            if (scope == nullptr) {
                return sym;
            }
        }
        return sym;
    }

    void replace_StructInstanceMember(ASR::StructInstanceMember_t* x) {
        ASR::symbol_t* copied = symbol_in_copy(x->m_m);
        if (copied != x->m_m) {
            x->m_m = copied;
        } else if (ASR::is_a<ASR::ExternalSymbol_t>(*x->m_m)) {
            ASR::symbol_t* target = ASRUtils::symbol_get_past_external(x->m_m);
            ASR::symbol_t* copy_target = symbol_in_copy(target);
            if (copy_target != target) {
                x->m_m = ASRUtils::import_struct_instance_member(
                    v.al, copy_target, current_scope);
            }
        }
        ASR::BaseExprReplacer<EditProcedureReplacer>::replace_StructInstanceMember(x);
    }

    void replace_StructConstructor(ASR::StructConstructor_t* x) {
        x->m_dt_sym = symbol_in_copy(x->m_dt_sym);
        ASR::BaseExprReplacer<EditProcedureReplacer>::replace_StructConstructor(x);
    }

    // The interface of a cast made at a call site of the copied procedure
    // is a symbol of that procedure, so the copy casts to its own copy.
    void replace_FunctionPointerCast(ASR::FunctionPointerCast_t* x) {
        if (x->m_to) {
            edit_symbol_pointer(to)
        }
        ASR::BaseExprReplacer<EditProcedureReplacer>::replace_FunctionPointerCast(x);
    }

};

class EditProcedureVisitor: public ASR::CallReplacerOnExpressionsVisitor<EditProcedureVisitor> {

    public:

    PassArrayByDataProcedureVisitor& v;
    EditProcedureReplacer replacer;

    EditProcedureVisitor(PassArrayByDataProcedureVisitor& v_):
    v(v_), replacer(v) {}

    void call_replacer() {
        replacer.current_expr = current_expr;
        replacer.current_scope = current_scope;
        replacer.replace_expr(*current_expr);
    }

    void visit_BlockCall(const ASR::BlockCall_t& x) {
        ASR::BlockCall_t& xx = const_cast<ASR::BlockCall_t&>(x);
        edit_symbol_reference(m)
        ASR::CallReplacerOnExpressionsVisitor<EditProcedureVisitor>::visit_BlockCall(x);
    }

    void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t& x) {
        ASR::AssociateBlockCall_t& xx = const_cast<ASR::AssociateBlockCall_t&>(x);
        edit_symbol_reference(m)
        ASR::CallReplacerOnExpressionsVisitor<EditProcedureVisitor>::visit_AssociateBlockCall(x);
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
        ASR::SubroutineCall_t& xx = const_cast<ASR::SubroutineCall_t&>(x);
        edit_symbol_reference(name)
        replacer.current_scope = current_scope;
        replacer.edit_original_name(xx.m_original_name);
        ASR::CallReplacerOnExpressionsVisitor<EditProcedureVisitor>::visit_SubroutineCall(x);
    }

    // The copy of a procedure shares the defined output bindings of its
    // StringFormats with the original, so a binding that names a symbol of
    // the original's scope is copied and made to name the symbol of the
    // same name in the copy's scope.
    void visit_StringFormat(const ASR::StringFormat_t& x) {
        ASR::StringFormat_t& xx = const_cast<ASR::StringFormat_t&>(x);
        auto outside = [&](ASR::symbol_t* sym) {
            if (sym == nullptr) {
                return false;
            }
            SymbolTable* sym_symtab = ASRUtils::symbol_parent_symtab(sym);
            return sym_symtab->get_counter() != current_scope->get_counter() &&
                !ASRUtils::is_parent(sym_symtab, current_scope);
        };
        auto in_scope = [&](ASR::symbol_t* sym) {
            if (!outside(sym)) {
                return sym;
            }
            ASR::symbol_t* resolved = current_scope->resolve_symbol(
                ASRUtils::symbol_name(sym));
            LCOMPILERS_ASSERT(resolved != nullptr);
            return resolved;
        };
        bool needs_copy = false;
        for (size_t i = 0; i < xx.n_dtio_bindings; i++) {
            ASR::dtio_binding_t &b = xx.m_dtio_bindings[i];
            needs_copy = needs_copy || outside(b.m_type_declaration) ||
                outside(b.m_procedure) || outside(b.m_callback);
        }
        if (needs_copy) {
            ASR::dtio_binding_t* bindings = v.al.allocate<ASR::dtio_binding_t>(
                xx.n_dtio_bindings);
            for (size_t i = 0; i < xx.n_dtio_bindings; i++) {
                bindings[i] = xx.m_dtio_bindings[i];
                bindings[i].m_type_declaration = in_scope(bindings[i].m_type_declaration);
                bindings[i].m_procedure = in_scope(bindings[i].m_procedure);
                bindings[i].m_callback = in_scope(bindings[i].m_callback);
            }
            xx.m_dtio_bindings = bindings;
        }
        ASR::CallReplacerOnExpressionsVisitor<EditProcedureVisitor>::visit_StringFormat(x);
    }

};

// Copying an input to contiguous storage must not make its descriptor or
// address observable. In particular, do not forward such an array to another
// procedure whose descriptor requirements are not known here.
class DescriptorWrapperSafety : public ASR::BaseWalkVisitor<DescriptorWrapperSafety> {
    std::set<ASR::symbol_t*> arrays;
public:
    bool safe = true;
    explicit DescriptorWrapperSafety(const std::set<ASR::symbol_t*>& arrays_)
        : arrays(arrays_) {}

    void visit_ArrayIsContiguous(const ASR::ArrayIsContiguous_t&) { safe = false; }
    void visit_CLoc(const ASR::CLoc_t&) { safe = false; }
    void visit_GetPointer(const ASR::GetPointer_t&) { safe = false; }
    void visit_PointerToCPtr(const ASR::PointerToCPtr_t&) { safe = false; }

    void visit_BlockCall(const ASR::BlockCall_t& x) {
        visit_Block(*ASR::down_cast<ASR::Block_t>(x.m_m));
    }

    bool uses_input(ASR::expr_t* expr) {
        struct ArrayUse : public ASR::BaseWalkVisitor<ArrayUse> {
            const std::set<ASR::symbol_t*>& arrays;
            bool found = false;
            explicit ArrayUse(const std::set<ASR::symbol_t*>& arrays_)
                : arrays(arrays_) {}
            void visit_Var(const ASR::Var_t& x) {
                found |= arrays.count(x.m_v) != 0;
            }
        };
        ArrayUse use(arrays);
        use.visit_expr(*expr);
        return use.found;
    }

    void visit_Associate(const ASR::Associate_t& x) {
        if (uses_input(x.m_value)) {
            if (ASR::is_a<ASR::Var_t>(*x.m_target)) {
                arrays.insert(ASR::down_cast<ASR::Var_t>(x.m_target)->m_v);
            } else {
                safe = false;
            }
        }
        ASR::BaseWalkVisitor<DescriptorWrapperSafety>::visit_Associate(x);
    }

    void check_args(ASR::call_arg_t* args, size_t n_args) {
        for (size_t i = 0; i < n_args; i++) {
            if (args[i].m_value && ASRUtils::is_array(
                    ASRUtils::expr_type(args[i].m_value))) {
                safe &= !uses_input(args[i].m_value);
            }
        }
    }

    void check_function(const ASR::Function_t& function) {
        size_t previous;
        do {
            previous = arrays.size();
            for (auto& item : function.m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Variable_t>(*item.second)) {
                    visit_Variable(*ASR::down_cast<ASR::Variable_t>(item.second));
                }
            }
            for (size_t i = 0; i < function.n_body; i++) visit_stmt(*function.m_body[i]);
        } while (safe && previous != arrays.size());
    }

    void visit_FunctionCall(const ASR::FunctionCall_t& x) {
        check_args(x.m_args, x.n_args);
        ASR::BaseWalkVisitor<DescriptorWrapperSafety>::visit_FunctionCall(x);
    }
    void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
        check_args(x.m_args, x.n_args);
        ASR::BaseWalkVisitor<DescriptorWrapperSafety>::visit_SubroutineCall(x);
    }
};

/*
    The following visitor replaces procedure calls with arrays as arguments
    to procedure calls having dimensional information passed as arguments. See example below,

        call f1(array1, array2)
        sum = f(array) + g(array)

    gets converted to,

        call f1_array1_array2(array1, m1, n1, array2, m2, n2)
        sum = f_array(array, m, n) + g_array(array, m, n)

    As can be seen dimensional information, m1, n1 is passed along
    with array1 and similarly m2, n2 is passed along with array2.
 */
class EditProcedureCallsVisitor : public ASR::ASRPassBaseWalkVisitor<EditProcedureCallsVisitor>
{
    private:

        Allocator& al;
        PassArrayByDataProcedureVisitor& v;
        std::set<ASR::symbol_t*>& not_to_be_erased;
        const LCompilers::PassOptions& pass_options;
        // Visiting the declaration of a variable or the signature of a
        // procedure, rather than a statement
        bool in_declaration = false;

    public:

        int get_index_kind() const {
            return pass_options.descriptor_index_64 ? 8 : 4;
        }

        EditProcedureCallsVisitor(Allocator& al_,
            PassArrayByDataProcedureVisitor& v_,
            std::set<ASR::symbol_t*>& not_to_be_erased_,
            const LCompilers::PassOptions& pass_options_):
        al(al_), v(v_), not_to_be_erased(not_to_be_erased_), pass_options(pass_options_) {}

        // The by-data copy of `old_sym`, or nullptr. A procedure nested in a
        // copied procedure has a copy in each of them; take the one that the
        // current scope sees.
        ASR::symbol_t* resolve_new_proc(ASR::symbol_t* old_sym) {
            ASR::symbol_t* ext_sym = ASRUtils::symbol_get_past_external(old_sym);
            if( v.proc2newproc.find(ext_sym) != v.proc2newproc.end() ) {
                ASR::symbol_t* new_sym = v.proc2newproc[ext_sym].first;
                SymbolTable* new_sym_scope = ASRUtils::symbol_parent_symtab(new_sym);
                ASR::asr_t* new_sym_parent = new_sym_scope->asr_owner;
                if ( ASR::is_a<ASR::symbol_t>(*new_sym_parent) &&
                        current_scope->get_counter() != new_sym_scope->get_counter() &&
                        !ASRUtils::is_parent(new_sym_scope, current_scope) ) {
                    ASR::symbol_t* resolved_parent_sym = resolve_new_proc(ASR::down_cast<ASR::symbol_t>(new_sym_parent));
                    if ( resolved_parent_sym != nullptr ) {
                        ASR::symbol_t* sym_to_return = ASRUtils::symbol_symtab(resolved_parent_sym)->get_symbol(ASRUtils::symbol_name(new_sym));
                        return sym_to_return ? sym_to_return : new_sym;
                    }
                }
                return new_sym;
            }
            return nullptr;
        }

        inline void get_dimensions(ASR::expr_t* array, Vec<ASR::expr_t*>& dims,
                                        Allocator& al_) {
            int index_kind = get_index_kind();
            ASR::ttype_t* array_type = ASRUtils::expr_type(array);
            // A physical cast's type is a copy of its argument's declared
            // type, which earlier passes do not update; for example, its
            // extent can still be the specification expression `count(x > 0)`.
            // Take the extents from the argument itself.
            ASR::ttype_t* storage_type = ASRUtils::expr_type(
                ASRUtils::get_past_array_physical_cast(array));
            if( ASRUtils::extract_n_dims_from_ttype(storage_type) ==
                    ASRUtils::extract_n_dims_from_ttype(array_type) ) {
                array_type = storage_type;
            }
            ASR::dimension_t* compile_time_dims = nullptr;
            int n_dims = checked_integer_cast<int>(ASRUtils::extract_dimensions_from_ttype(array_type, compile_time_dims));
            if( n_dims == 0 ) {
                ASR::ttype_t* scalar_type = ASRUtils::type_get_past_allocatable_pointer(array_type);
                if( scalar_type && ASR::is_a<ASR::String_t>(*scalar_type) ) {
                    ASRUtils::ASRBuilder builder(al_, array->base.loc);
                    ASR::expr_t* length = builder.StringLen(array);
                    dims.push_back(al_, length);
                    return;
                }
            }
            ASRUtils::ExprStmtDuplicator length_duplicator(al_);
            for( int i = 0; i < n_dims; i++ ) {
                ASR::expr_t* length = compile_time_dims[i].m_length;
                if( length != nullptr ) {
                    // The argument gets its own copy of the extent: later
                    // passes rewrite it in place (inlining a call in it, for
                    // example), and the extent must not change with it.
                    length = length_duplicator.duplicate_expr(length);
                }
                if( length == nullptr ) {
                    if (ASRUtils::is_allocatable(array_type)) {
                        length = ASRUtils::get_size(array, i + 1, al_);
                    } else {
                        // Pass the extent (ubound - lbound + 1), not the
                        // upper bound. The callee stores this value as the
                        // dimension's extent in its descriptor; using ubound
                        // would corrupt the upper bound for arrays with
                        // non-default lower bounds.
                        ASR::expr_t* ub = PassUtils::get_bound(array, i + 1, "ubound", al_, index_kind);
                        ASR::expr_t* lb = PassUtils::get_bound(array, i + 1, "lbound", al_, index_kind);
                        ASR::ttype_t* int_t = ASRUtils::TYPE(ASR::make_Integer_t(al_, array->base.loc, index_kind));
                        ASR::expr_t* one = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al_, array->base.loc, 1, int_t));
                        ASR::expr_t* ub_minus_lb = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al_, array->base.loc,
                            ub, ASR::binopType::Sub, lb, int_t, nullptr));
                        length = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al_, array->base.loc,
                            ub_minus_lb, ASR::binopType::Add, one, int_t, nullptr));
                    }
                }
                if ( ASRUtils::is_integer(*ASRUtils::expr_type(length)) ) {
                    ASR::Integer_t* int_type = ASR::down_cast<ASR::Integer_t>(ASRUtils::type_get_past_array(
                                                ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(length))));
                    if (int_type->m_kind != index_kind) {
                        // Cast to target index kind
                        length = ASRUtils::EXPR(ASRUtils::make_Cast_t_value(al_, length->base.loc, length, ASR::cast_kindType::IntegerToInteger,
                            ASRUtils::TYPE(ASR::make_Integer_t(al_, length->base.loc, index_kind))));
                    }

                }
                dims.push_back(al_, length);
            }
        }

        int64_t get_expected_n_dims(ASR::symbol_t* subrout_sym, size_t arg_idx) {
            if( !ASR::is_a<ASR::Function_t>(*subrout_sym) ) {
                return -1;
            }
            ASR::Function_t* subrout = ASR::down_cast<ASR::Function_t>(subrout_sym);
            ASR::expr_t** args = subrout->m_args;
            size_t n_args = subrout->n_args;
            auto inplace = v.proc2inplace.find(subrout_sym);
            if( inplace != v.proc2inplace.end() ) {
                // The procedure was transformed in place, so its own argument
                // list already carries the extents. The call site does not
                // yet, so match it against the list it was written for.
                args = inplace->second.args;
                n_args = inplace->second.n_args;
            }
            if( arg_idx >= n_args ) {
                return -1;
            }
            if( !ASR::is_a<ASR::Var_t>(*args[arg_idx]) ) {
                return -1;
            }
            ASR::Variable_t* arg = ASRUtils::EXPR2VAR(args[arg_idx]);
            ASR::dimension_t* dims = nullptr;
            return ASRUtils::extract_dimensions_from_ttype(arg->m_type, dims);
        }

        ASR::expr_t* maybe_cast_class_arg_to_struct(ASR::symbol_t* subrout_sym,
            size_t arg_idx, ASR::expr_t* arg_expr) {
            if( arg_expr == nullptr || !ASR::is_a<ASR::Function_t>(*subrout_sym) ) {
                return arg_expr;
            }
            ASR::Function_t* subrout = ASR::down_cast<ASR::Function_t>(subrout_sym);
            if( arg_idx >= subrout->n_args || !ASR::is_a<ASR::Var_t>(*subrout->m_args[arg_idx]) ) {
                return arg_expr;
            }

            ASR::expr_t* formal_arg = subrout->m_args[arg_idx];
            ASR::ttype_t* formal_arg_full_type = ASRUtils::expr_type(formal_arg);
            if (ASRUtils::is_allocatable(formal_arg_full_type) ||
                ASRUtils::is_pointer(formal_arg_full_type)) {
                return arg_expr;
            }
            if (!ASR::is_a<ASR::ArrayItem_t>(*arg_expr)) {
                return arg_expr;
            }
            ASR::ttype_t* actual_type = ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::expr_type(arg_expr));
            ASR::ttype_t* formal_type = ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::expr_type(formal_arg));

            if( !actual_type || !formal_type ||
                !ASR::is_a<ASR::StructType_t>(*actual_type) ||
                !ASR::is_a<ASR::StructType_t>(*formal_type) ) {
                return arg_expr;
            }

            if( !ASRUtils::is_class_type(actual_type) || ASRUtils::is_class_type(formal_type) ) {
                return arg_expr;
            }

            ASR::symbol_t* actual_struct_sym = ASRUtils::symbol_get_past_external(
                ASRUtils::get_struct_sym_from_struct_expr(arg_expr));
            ASR::symbol_t* formal_struct_sym = ASRUtils::symbol_get_past_external(
                ASRUtils::get_struct_sym_from_struct_expr(formal_arg));
            if( !actual_struct_sym || !formal_struct_sym ||
                !ASR::is_a<ASR::Struct_t>(*actual_struct_sym) ||
                !ASR::is_a<ASR::Struct_t>(*formal_struct_sym) ) {
                return arg_expr;
            }

            if( actual_struct_sym != formal_struct_sym ) {
                return arg_expr;
            }

            return ASRUtils::EXPR(ASR::make_Cast_t(al, arg_expr->base.loc, arg_expr,
                ASR::cast_kindType::ClassToStruct,
                ASRUtils::duplicate_type(al, ASRUtils::expr_type(formal_arg)), nullptr, nullptr));
        }

        Vec<ASR::call_arg_t> construct_new_args(ASR::symbol_t* subrout_sym,
            size_t n_args, ASR::call_arg_t* orig_args, std::vector<size_t>& indices) {
            // A device backend hands every array over as a bare pointer, so
            // a physical cast has nothing to convert there; inserting one only
            // puts a temporary pointer between the caller and the callee.
            bool add_physical_cast =
                v.proc2inplace.find(subrout_sym) == v.proc2inplace.end();
            Vec<ASR::call_arg_t> new_args;
            new_args.reserve(al, n_args);
            for( size_t i = 0; i < n_args; i++ ) {
                if (orig_args[i].m_value == nullptr ||
                        ASR::is_a<ASR::BufferCast_t>(*orig_args[i].m_value)) {
                    new_args.push_back(al, orig_args[i]);
                    continue;
                } else if (std::find(indices.begin(), indices.end(), i) == indices.end()) {
                    orig_args[i].m_value = maybe_cast_class_arg_to_struct(
                        subrout_sym, i, orig_args[i].m_value);
                    // The function parameter expects PointerArray but the actual
                    // call arg may be DescriptorArray (e.g. a temp created by
                    // subroutine_from_function). Add ArrayPhysicalCast.
                    ASR::ttype_t* arg_type = ASRUtils::expr_type(orig_args[i].m_value);
                    if (add_physical_cast && ASRUtils::is_array(arg_type)) {
                        ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(
                            ASRUtils::type_get_past_allocatable(
                                ASRUtils::type_get_past_pointer(arg_type)));
                        if (array_t->m_physical_type == ASR::array_physical_typeType::DescriptorArray) {
                            ASR::FunctionType_t* ft = ASRUtils::get_FunctionType(subrout_sym);
                            size_t param_idx = i;
                            if (param_idx < ft->n_arg_types &&
                                    ASRUtils::is_array(ft->m_arg_types[param_idx])) {
                                ASR::Array_t* param_array = ASR::down_cast<ASR::Array_t>(
                                    ASRUtils::type_get_past_allocatable(
                                        ASRUtils::type_get_past_pointer(ft->m_arg_types[param_idx])));
                                if (param_array->m_physical_type == ASR::array_physical_typeType::PointerArray) {
                                    ASR::expr_t* physical_cast = ASRUtils::EXPR(
                                        ASRUtils::make_ArrayPhysicalCast_t_util(
                                            al, orig_args[i].m_value->base.loc,
                                            orig_args[i].m_value, array_t->m_physical_type,
                                            ASR::array_physical_typeType::PointerArray,
                                            ASRUtils::duplicate_type(al, arg_type, nullptr,
                                                ASR::array_physical_typeType::PointerArray, true),
                                            nullptr));
                                    orig_args[i].m_value = physical_cast;
                                }
                            }
                        }
                    }
                    new_args.push_back(al, orig_args[i]);
                    continue;
                }

                ASR::expr_t* orig_arg_i = orig_args[i].m_value;
                ASR::ttype_t* orig_arg_type = ASRUtils::expr_type(orig_arg_i);
                if( add_physical_cast && ASRUtils::is_array(orig_arg_type) ) {
                    ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(
                        ASRUtils::type_get_past_allocatable(ASRUtils::type_get_past_pointer(orig_arg_type)));
                    if( array_t->m_physical_type != ASR::array_physical_typeType::PointerArray ) {
                        // Every argument in `indices` is an assumed-shape
                        // dummy, which this pass turns into a data pointer
                        // whose extents travel as separate arguments. The cast
                        // target therefore describes the dummy's declared
                        // shape, which declares no extent: a call-site size
                        // check must not measure it against the actual
                        // argument's extents.
                        ASR::FunctionType_t* ft = ASRUtils::get_FunctionType(subrout_sym);
                        ASR::dimension_t* formal_dims = nullptr;
                        int n_formal_dims = (i < ft->n_arg_types) ?
                            checked_integer_cast<int>(
                                ASRUtils::extract_dimensions_from_ttype(
                                    ft->m_arg_types[i], formal_dims)) : 0;
                        Vec<ASR::dimension_t> cast_dims;
                        ASR::ttype_t* cast_type = nullptr;
                        if ((size_t) n_formal_dims == array_t->n_dims) {
                            cast_dims.reserve(al, n_formal_dims);
                            for (int di = 0; di < n_formal_dims; di++) {
                                ASR::dimension_t dim;
                                dim.loc = formal_dims[di].loc;
                                dim.m_start = nullptr;
                                dim.m_length = nullptr;
                                cast_dims.push_back(al, dim);
                            }
                            cast_type = ASRUtils::duplicate_type(al, orig_arg_type,
                                &cast_dims, ASR::array_physical_typeType::PointerArray, true);
                        } else {
                            cast_type = ASRUtils::duplicate_type(al, orig_arg_type,
                                nullptr, ASR::array_physical_typeType::PointerArray, true);
                        }
                        ASR::expr_t* physical_cast = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                            al, orig_arg_i->base.loc, orig_arg_i, array_t->m_physical_type,
                            ASR::array_physical_typeType::PointerArray, cast_type, nullptr));
                        ASR::call_arg_t physical_cast_arg;
                        physical_cast_arg.loc = orig_arg_i->base.loc;
                        physical_cast_arg.m_value = physical_cast;
                        new_args.push_back(al, physical_cast_arg);
                    } else {
                        new_args.push_back(al, orig_args[i]);
                    }
                } else {
                    new_args.push_back(al, orig_args[i]);
                }

                Vec<ASR::expr_t*> actual_dim_vars;
                actual_dim_vars.reserve(al, 2);
                get_dimensions(orig_arg_i, actual_dim_vars, al);

                int64_t expected_n_dims = get_expected_n_dims(subrout_sym, i);
                Vec<ASR::expr_t*> dim_vars;
                dim_vars.reserve(al, actual_dim_vars.size());

                if( expected_n_dims <= 0 ||
                    (size_t) expected_n_dims == actual_dim_vars.size() ) {
                    for( size_t j = 0; j < actual_dim_vars.size(); j++ ) {
                        dim_vars.push_back(al, actual_dim_vars[j]);
                    }
                } else {
                    ASRUtils::ASRBuilder builder(al, orig_arg_i->base.loc);
                    if( (size_t) expected_n_dims < actual_dim_vars.size() ) {
                        for( int64_t j = 0; j < expected_n_dims - 1; j++ ) {
                            dim_vars.push_back(al, actual_dim_vars[j]);
                        }
                        ASR::expr_t* tail_prod = actual_dim_vars[expected_n_dims - 1];
                        for( size_t j = (size_t) expected_n_dims; j < actual_dim_vars.size(); j++ ) {
                            tail_prod = builder.Mul(tail_prod, actual_dim_vars[j]);
                        }
                        dim_vars.push_back(al, tail_prod);
                    } else {
                        for( size_t j = 0; j < actual_dim_vars.size(); j++ ) {
                            dim_vars.push_back(al, actual_dim_vars[j]);
                        }
                        int index_kind = get_index_kind();
                        for( int64_t j = (int64_t) actual_dim_vars.size(); j < expected_n_dims; j++ ) {
                            dim_vars.push_back(al, make_ConstantWithKind(make_IntegerConstant_t, make_Integer_t, 1, index_kind, orig_arg_i->base.loc));
                        }
                    }
                }

                for( size_t j = 0; j < dim_vars.size(); j++ ) {
                    ASR::call_arg_t dim_var;
                    dim_var.loc = dim_vars[j]->base.loc;
                    dim_var.m_value = dim_vars[j];
                    new_args.push_back(al, dim_var);
                }
            }
            return new_args;
        }

        std::set<ASR::symbol_t*> wrapped_entries;

        void wrap_descriptor_entries() {
            for (auto& entry : v.proc2newproc) {
                if (!ASR::is_a<ASR::Function_t>(*entry.first)) continue;
                ASR::Function_t* original = ASR::down_cast<ASR::Function_t>(entry.first);
                ASR::FunctionType_t* ft = ASRUtils::get_FunctionType(original);
                if (original->m_symtab->parent->get_symbol(original->m_name) != entry.first ||
                        original->m_return_var || original->n_body == 0 ||
                        ft->m_deftype != ASR::deftypeType::Implementation ||
                        ft->m_abi != ASR::abiType::Source || original->m_gpu ||
                        ASRUtils::runs_on_device(*original)) continue;

                std::set<ASR::symbol_t*> arguments, arrays;
                bool eligible = true;
                for (size_t i = 0; i < original->n_args; i++) {
                    ASR::Variable_t* arg = ASRUtils::expr_to_variable_or_null(original->m_args[i]);
                    if (!arg) { eligible = false; break; }
                    arguments.insert(&arg->base);
                    if (arg->m_presence != ASR::presenceType::Required ||
                            ASRUtils::is_allocatable(arg->m_type) ||
                            ASRUtils::is_pointer(arg->m_type) || arg->m_target_attr ||
                            arg->m_is_volatile || arg->m_is_asynchronous || arg->n_codims ||
                            ASRUtils::has_ignore_tkr(arg)) {
                        eligible = false;
                        break;
                    }
                    if (!ASRUtils::is_array(arg->m_type)) {
                        // Optional lowering replaces OPTIONAL with required
                        // dummies and logical presence flags. Keep those
                        // entries unchanged by accepting only numeric scalars
                        // and derived-type receivers.
                        bool receiver = ASR::is_a<ASR::StructType_t>(*arg->m_type);
                        if (!(ASRUtils::is_integer(*arg->m_type) ||
                              ASRUtils::is_real(*arg->m_type) ||
                              ASRUtils::is_complex(*arg->m_type) ||
                              receiver) ||
                                (receiver && arg->m_intent == ASRUtils::intent_out)) eligible = false;
                        continue;
                    }
                    ASR::ttype_t* element = ASRUtils::type_get_past_array(arg->m_type);
                    ASR::dimension_t* dims;
                    size_t rank = ASRUtils::extract_dimensions_from_ttype(arg->m_type, dims);
                    bool assumed_shape = true;
                    for (size_t j = 0; j < rank; j++) assumed_shape &= !dims[j].m_length;
                    bool supported_intent =
                        arg->m_intent == ASRUtils::intent_in ||
                        arg->m_intent == ASRUtils::intent_out ||
                        arg->m_intent == ASRUtils::intent_inout ||
                        arg->m_intent == ASRUtils::intent_unspecified;
                    if (!supported_intent || !assumed_shape ||
                            !(ASRUtils::is_integer(*element) || ASRUtils::is_real(*element) ||
                              ASRUtils::is_complex(*element)) ||
                            std::find(entry.second.second.begin(), entry.second.second.end(), i)
                                == entry.second.second.end()) {
                        eligible = false;
                        break;
                    }
                    arrays.insert(&arg->base);
                }
                if (!eligible || arrays.empty()) continue;

                // Saved state and contained procedures belong to this entry;
                // do not move their ownership to a specialised copy.
                std::vector<SymbolTable*> scopes{original->m_symtab};
                for (size_t i = 0; i < scopes.size() && eligible; i++) {
                    for (auto& item : scopes[i]->get_scope()) {
                        if (ASR::is_a<ASR::ExternalSymbol_t>(*item.second)) continue;
                        if (ASR::is_a<ASR::Block_t>(*item.second)) {
                            scopes.push_back(ASR::down_cast<ASR::Block_t>(
                                item.second)->m_symtab);
                            continue;
                        }
                        if (!ASR::is_a<ASR::Variable_t>(*item.second)) {
                            eligible = false;
                            break;
                        }
                        ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(item.second);
                        if (arguments.count(item.second)) continue;
                        ASR::ttype_t* element = ASRUtils::type_get_past_array(
                            ASRUtils::type_get_past_allocatable_pointer(var->m_type));
                        if (var->m_storage == ASR::storage_typeType::Save ||
                                var->m_storage == ASR::storage_typeType::Threadprivate ||
                                var->m_common_block ||
                                !(ASRUtils::is_integer(*element) || ASRUtils::is_real(*element) ||
                                  ASRUtils::is_complex(*element) || ASRUtils::is_logical(*element))) {
                            eligible = false;
                            break;
                        }
                    }
                }
                if (!eligible) continue;
                DescriptorWrapperSafety safety(arrays);
                safety.check_function(*original);
                if (!safety.safe) continue;

                struct SignatureSymbols : public ASR::BaseWalkVisitor<SignatureSymbols> {
                    std::set<ASR::symbol_t*> needed;
                    bool safe = true;
                    void visit_Var(const ASR::Var_t& x) {
                        if (needed.insert(x.m_v).second &&
                                ASR::is_a<ASR::Variable_t>(*x.m_v)) {
                            visit_Variable(*ASR::down_cast<ASR::Variable_t>(x.m_v));
                        }
                    }
                    // A specification function must not be evaluated twice.
                    void visit_FunctionCall(const ASR::FunctionCall_t&) { safe = false; }
                } signature;
                for (size_t i = 0; i < original->n_args; i++) {
                    signature.visit_expr(*original->m_args[i]);
                }
                if (!signature.safe) continue;

                current_scope = original->m_symtab;
                Vec<ASR::call_arg_t> args;
                args.reserve(al, original->n_args);
                for (size_t i = 0; i < original->n_args; i++) {
                    ASR::call_arg_t arg;
                    arg.loc = original->m_args[i]->base.loc;
                    arg.m_value = original->m_args[i];
                    args.push_back(al, arg);
                }
                Vec<ASR::call_arg_t> converted = construct_new_args(entry.first,
                    args.size(), args.p, entry.second.second);
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 1);
                body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(al,
                    original->base.base.loc, entry.second.first, entry.second.first,
                    converted.p, converted.size(), nullptr, false)));
                original->m_body = body.p;
                original->n_body = body.size();

                // The old automatic arrays are owned by the data-ABI body.
                // Retain only the declarations needed by the original signature,
                // including the transitive dependencies of its bounds.
                std::vector<std::string> unused;
                for (auto& item : current_scope->get_scope()) {
                    if ((ASR::is_a<ASR::Variable_t>(*item.second) &&
                            !signature.needed.count(item.second)) ||
                            ASR::is_a<ASR::Block_t>(*item.second)) unused.push_back(item.first);
                }
                for (auto& name : unused) current_scope->erase_symbol(name);
                wrapped_entries.insert(entry.first);
            }
            current_scope = nullptr;
        }

        // Whether a result argument of the type `type` is passed on to the
        // by-data clone as it is: it is a number or a logical, or an array of
        // them that neither procedure allocates or associates.
        static bool is_forwardable_result(ASR::ttype_t* type) {
            if (ASRUtils::is_allocatable(type) || ASRUtils::is_pointer(type) ||
                    ASRUtils::is_assumed_rank_array(type)) {
                return false;
            }
            ASR::ttype_t* element = ASRUtils::extract_type(type);
            return ASR::is_a<ASR::Integer_t>(*element) ||
                ASR::is_a<ASR::Real_t>(*element) ||
                ASR::is_a<ASR::Complex_t>(*element) ||
                ASR::is_a<ASR::Logical_t>(*element);
        }

        // Whether `arg` is of derived type and the type is declared outside of
        // the procedure with the symbol table `symtab`, which may import it.
        static bool is_struct_with_accessible_declaration(const ASR::Variable_t& arg,
                const SymbolTable* symtab) {
            return ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(arg.m_type)) &&
                arg.m_type_declaration != nullptr &&
                (ASRUtils::symbol_parent_symtab(arg.m_type_declaration) != symtab ||
                    ASR::is_a<ASR::ExternalSymbol_t>(*arg.m_type_declaration));
        }

        // For descriptor entries that were not replaced by wrap_descriptor_entries
        // (for instance because they have optional array dummies or fixed-size
        // array arguments), prepend a fast-path contiguity dispatch under --fast:
        // when all present assumed-shape descriptor dummies are contiguous at
        // runtime, tail-call the by-data specialization directly without copying
        // or modifying the general fallback body.
        void prepend_contiguous_dispatch_for_descriptor_entries() {
            for (auto& entry : v.proc2newproc) {
                if (wrapped_entries.count(entry.first)) continue;
                if (!ASR::is_a<ASR::Function_t>(*entry.first)) continue;
                ASR::Function_t* original = ASR::down_cast<ASR::Function_t>(entry.first);
                ASR::FunctionType_t* ft = ASRUtils::get_FunctionType(original);
                if (original->m_symtab->parent->get_symbol(original->m_name) != entry.first ||
                        original->m_return_var || original->n_body == 0 ||
                        ft->m_deftype != ASR::deftypeType::Implementation ||
                        ft->m_abi != ASR::abiType::Source || original->m_gpu ||
                        ASRUtils::runs_on_device(*original) ||
                        entry.second.second.empty()) {
                    continue;
                }
                if (v.proc2inplace.find(entry.first) != v.proc2inplace.end()) continue;

                // Validate all arguments of `original` and locate optional
                // presence flags for any converted descriptor array dummies.
                const std::vector<size_t>& indices = entry.second.second;
                std::set<size_t> idx_set(indices.begin(), indices.end());
                std::set<ASR::symbol_t*> arrays;
                std::map<size_t, ASR::expr_t*> optional_presence;
                bool ok = true;
                for (auto& item : original->m_symtab->get_scope()) {
                    if (ASR::is_a<ASR::Function_t>(*item.second)) {
                        ok = false;
                        break;
                    }
                }
                for (size_t i = 0; i < original->n_args && ok; i++) {
                    ASR::Variable_t* arg = ASRUtils::expr_to_variable_or_null(original->m_args[i]);
                    if (!arg || ASRUtils::has_ignore_tkr(arg)) {
                        ok = false;
                        break;
                    }
                    if (arg->m_storage == ASR::storage_typeType::ResultArgument &&
                            (idx_set.count(i) || !is_forwardable_result(arg->m_type))) {
                        ok = false;
                        break;
                    }
                    if (idx_set.count(i)) {
                        if (!ASRUtils::is_array(arg->m_type) ||
                                ASRUtils::is_allocatable(arg->m_type) ||
                                ASRUtils::is_pointer(arg->m_type) ||
                                ASRUtils::is_assumed_rank_array(arg->m_type) ||
                                ASRUtils::extract_physical_type(arg->m_type) !=
                                    ASR::array_physical_typeType::DescriptorArray ||
                                arg->m_presence != ASR::presenceType::Required ||
                                arg->m_is_volatile || arg->m_is_asynchronous ||
                                arg->n_codims != 0) {
                            ok = false;
                            break;
                        }
                        arrays.insert(&arg->base);
                        if (i + 1 < original->n_args) {
                            ASR::Variable_t* next_arg = ASRUtils::expr_to_variable_or_null(
                                original->m_args[i + 1]);
                            if (next_arg != nullptr &&
                                    ASRUtils::is_logical(*next_arg->m_type) &&
                                    std::string(next_arg->m_name) ==
                                        std::string("__libasr_is_present_") + arg->m_name) {
                                optional_presence[i] = original->m_args[i + 1];
                            }
                        }
                    }
                }
                if (!ok || arrays.empty()) continue;

                // Outline the general descriptor fallback body into a cold
                // sibling helper when every dummy has primitive element type
                // and constant/assumed dimensions, or is a scalar of derived or
                // deferred-length character type, so the public entry stays a
                // tiny zero-stack-frame tail-call dispatcher into the by-data
                // clone (avoiding allocating local arrays / arena buffers on
                // the contiguous fast path).
                bool can_outline = true;
                for (const auto& kv : original->m_symtab->get_scope()) {
                    if (ASR::is_a<ASR::Struct_t>(*kv.second) ||
                            ASR::is_a<ASR::Enum_t>(*kv.second) ||
                            ASR::is_a<ASR::Union_t>(*kv.second)) {
                        can_outline = false;
                        break;
                    }
                    if (ASR::is_a<ASR::Variable_t>(*kv.second)) {
                        ASR::Variable_t* lv = ASR::down_cast<ASR::Variable_t>(kv.second);
                        if (lv->m_storage == ASR::storage_typeType::Save) {
                            can_outline = false;
                            break;
                        }
                    }
                }
                if (can_outline) {
                    for (size_t i = 0; i < original->n_args; i++) {
                        ASR::Variable_t* arg = ASRUtils::expr_to_variable_or_null(original->m_args[i]);
                        if (!arg || arg->m_symbolic_value || arg->m_value) {
                            can_outline = false;
                            break;
                        }
                        ASR::ttype_t* base_ty = ASRUtils::extract_type(arg->m_type);
                        // A scalar that is only passed on
                        if (!ASRUtils::is_array(arg->m_type) &&
                                (is_struct_with_accessible_declaration(*arg,
                                    original->m_symtab) ||
                                (ASR::is_a<ASR::String_t>(*base_ty) &&
                                    ASR::down_cast<ASR::String_t>(base_ty)->m_len_kind ==
                                        ASR::string_length_kindType::DeferredLength))) {
                            continue;
                        }
                        if (arg->m_type_declaration != nullptr) {
                            can_outline = false;
                            break;
                        }
                        if (!(ASR::is_a<ASR::Integer_t>(*base_ty) ||
                              ASR::is_a<ASR::Real_t>(*base_ty) ||
                              ASR::is_a<ASR::Complex_t>(*base_ty) ||
                              ASR::is_a<ASR::Logical_t>(*base_ty))) {
                            can_outline = false;
                            break;
                        }
                        if (ASRUtils::is_array(arg->m_type)) {
                            ASR::dimension_t* dims = nullptr;
                            size_t nd = ASRUtils::extract_dimensions_from_ttype(arg->m_type, dims);
                            for (size_t d = 0; d < nd; d++) {
                                if ((dims[d].m_start && !ASR::is_a<ASR::IntegerConstant_t>(*dims[d].m_start)) ||
                                    (dims[d].m_length && !ASR::is_a<ASR::IntegerConstant_t>(*dims[d].m_length))) {
                                    can_outline = false;
                                    break;
                                }
                            }
                            if (!can_outline) break;
                        }
                    }
                }

                ASR::symbol_t* fallback_sym = nullptr;
                if (can_outline) {
                    SymbolTable* parent_scope = original->m_symtab->parent;
                    std::string fallback_name = parent_scope->get_unique_name(
                        std::string(original->m_name) + "__strided");
                    ASR::asr_t* fallback_asr = ASRUtils::make_Function_t_util(
                        al, original->base.base.loc,
                        original->m_symtab, s2c(al, fallback_name),
                        original->m_dependencies, original->n_dependencies,
                        original->m_args, original->n_args,
                        original->m_body, original->n_body,
                        nullptr, ft->m_abi, ASR::accessType::Private, ft->m_deftype,
                        nullptr, ft->m_elemental, ft->m_pure, ft->m_module,
                        ft->m_inline, ft->m_static,
                        ft->m_restrictions, ft->n_restrictions,
                        false, false, false);
                    fallback_sym = ASR::down_cast<ASR::symbol_t>(fallback_asr);
                    original->m_symtab->asr_owner = fallback_asr;
                    parent_scope->add_symbol(fallback_name, fallback_sym);

                    SymbolTable* wrapper_symtab = al.make_new<SymbolTable>(parent_scope);
                    wrapper_symtab->asr_owner = (ASR::asr_t*)original;
                    ASRUtils::SymbolDuplicator dup(al);
                    Vec<ASR::expr_t*> wrapper_args;
                    wrapper_args.reserve(al, original->n_args);
                    optional_presence.clear();
                    for (size_t i = 0; i < original->n_args; i++) {
                        ASR::Variable_t* old_arg = ASRUtils::expr_to_variable_or_null(original->m_args[i]);
                        dup.duplicate_symbol((ASR::symbol_t*)old_arg, wrapper_symtab);
                        ASR::symbol_t* new_arg = wrapper_symtab->get_symbol(old_arg->m_name);
                        ASR::symbol_t* declaration = old_arg->m_type_declaration;
                        if (declaration != nullptr && ASRUtils::symbol_parent_symtab(
                                declaration) == original->m_symtab) {
                            // The type is imported in the procedure itself
                            const char* name = ASRUtils::symbol_name(declaration);
                            if (wrapper_symtab->get_symbol(name) == nullptr) {
                                dup.duplicate_symbol(declaration, wrapper_symtab);
                            }
                            ASR::down_cast<ASR::Variable_t>(new_arg)->m_type_declaration =
                                wrapper_symtab->get_symbol(name);
                        }
                        wrapper_args.push_back(al, ASRUtils::EXPR(
                            ASR::make_Var_t(al, original->m_args[i]->base.loc, new_arg)));
                    }
                    original->m_symtab = wrapper_symtab;
                    original->m_args = wrapper_args.p;
                    original->n_args = wrapper_args.size();
                    for (size_t i : indices) {
                        ASR::Variable_t* arg = ASRUtils::expr_to_variable_or_null(original->m_args[i]);
                        if (i + 1 < original->n_args) {
                            ASR::Variable_t* next_arg = ASRUtils::expr_to_variable_or_null(
                                original->m_args[i + 1]);
                            if (next_arg != nullptr &&
                                    ASRUtils::is_logical(*next_arg->m_type) &&
                                    std::string(next_arg->m_name) ==
                                        std::string("__libasr_is_present_") + arg->m_name) {
                                optional_presence[i] = original->m_args[i + 1];
                            }
                        }
                    }
                    Vec<char*> wdeps;
                    wdeps.reserve(al, 2);
                    wdeps.push_back(al, ASRUtils::symbol_name(entry.second.first));
                    wdeps.push_back(al, ASRUtils::symbol_name(fallback_sym));
                    original->m_dependencies = wdeps.p;
                    original->n_dependencies = wdeps.size();
                }

                current_scope = original->m_symtab;
                const Location& loc = original->base.base.loc;
                ASRUtils::ASRBuilder b(al, loc);
                ASR::ttype_t* bool_t = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4));
                int index_kind = get_index_kind();
                ASR::ttype_t* idx_t = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, index_kind));

                auto make_local = [&](const std::string& hint, ASR::ttype_t* t) -> ASR::expr_t* {
                    std::string name = current_scope->get_unique_name(hint);
                    ASR::symbol_t* sym = ASR::down_cast<ASR::symbol_t>(
                        ASRUtils::make_Variable_t_util(al, loc, current_scope,
                            s2c(al, name), nullptr, 0, ASR::intentType::Local,
                            nullptr, nullptr, ASR::storage_typeType::Default, t,
                            nullptr, ASR::abiType::Source, ASR::accessType::Public,
                            ASR::presenceType::Required, false));
                    current_scope->add_symbol(name, sym);
                    return ASRUtils::EXPR(ASR::make_Var_t(al, loc, sym));
                };

                ASR::expr_t* all_contig = make_local("__all_contig", bool_t);
                Vec<ASR::stmt_t*> prefix;
                prefix.reserve(al, indices.size() + 3);
                prefix.push_back(al, b.Assignment(all_contig,
                    ASRUtils::EXPR(ASR::make_LogicalConstant_t(al, loc, true, bool_t))));

                for (size_t i : indices) {
                    ASR::expr_t* arr_expr = original->m_args[i];
                    ASR::expr_t* is_c = ASRUtils::EXPR(ASR::make_ArrayIsContiguous_t(
                        al, loc, arr_expr, bool_t, nullptr));
                    ASR::expr_t* guard = all_contig;
                    auto pit = optional_presence.find(i);
                    if (pit != optional_presence.end()) {
                        guard = b.And(all_contig, pit->second);
                    }
                    Vec<ASR::stmt_t*> then_b; then_b.reserve(al, 1);
                    then_b.push_back(al, b.Assignment(all_contig, is_c));
                    prefix.push_back(al, ASRUtils::STMT(ASR::make_If_t(
                        al, loc, nullptr, guard, then_b.p, then_b.size(), nullptr, 0)));
                }

                // Inside `if (__all_contig)`: extract dimensions (guarded for
                // optional dummies), call the by-data clone, and return.
                Vec<ASR::stmt_t*> fast_body;
                fast_body.reserve(al, indices.size() * 2 + 2);
                Vec<ASR::call_arg_t> call_args;
                call_args.reserve(al, original->n_args + indices.size() * 2);

                for (size_t i = 0; i < original->n_args; i++) {
                    if (!idx_set.count(i)) {
                        ASR::call_arg_t ca;
                        ca.loc = original->m_args[i]->base.loc;
                        ca.m_value = original->m_args[i];
                        call_args.push_back(al, ca);
                        continue;
                    }
                    ASR::expr_t* orig_arg_i = original->m_args[i];
                    ASR::ttype_t* orig_arg_type = ASRUtils::expr_type(orig_arg_i);
                    ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(
                        ASRUtils::type_get_past_allocatable(
                            ASRUtils::type_get_past_pointer(orig_arg_type)));
                    Vec<ASR::dimension_t> cast_dims;
                    cast_dims.reserve(al, array_t->n_dims);
                    for (size_t di = 0; di < array_t->n_dims; di++) {
                        ASR::dimension_t dim;
                        dim.loc = loc;
                        dim.m_start = nullptr;
                        dim.m_length = nullptr;
                        cast_dims.push_back(al, dim);
                    }
                    ASR::ttype_t* cast_type = ASRUtils::duplicate_type(al, orig_arg_type,
                        &cast_dims, ASR::array_physical_typeType::PointerArray, true);
                    ASR::expr_t* physical_cast = ASRUtils::EXPR(
                        ASRUtils::make_ArrayPhysicalCast_t_util(
                            al, loc, orig_arg_i, array_t->m_physical_type,
                            ASR::array_physical_typeType::PointerArray, cast_type, nullptr));
                    ASR::call_arg_t ca;
                    ca.loc = loc;
                    ca.m_value = physical_cast;
                    call_args.push_back(al, ca);

                    auto pit = optional_presence.find(i);
                    if (pit != optional_presence.end()) {
                        std::vector<ASR::expr_t*> dvars;
                        dvars.reserve(array_t->n_dims);
                        Vec<ASR::stmt_t*> set_dims;
                        set_dims.reserve(al, array_t->n_dims);
                        for (size_t di = 0; di < array_t->n_dims; di++) {
                            ASR::expr_t* dv = make_local("__contig_dim", idx_t);
                            dvars.push_back(dv);
                            fast_body.push_back(al, b.Assignment(dv,
                                ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0, idx_t))));
                            ASR::expr_t* sz = ASRUtils::EXPR(ASR::make_ArraySize_t(
                                al, loc, orig_arg_i,
                                ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                                    al, loc, static_cast<int64_t>(di + 1), idx_t)),
                                idx_t, nullptr));
                            set_dims.push_back(al, b.Assignment(dv, sz));
                        }
                        fast_body.push_back(al, ASRUtils::STMT(ASR::make_If_t(
                            al, loc, nullptr, pit->second,
                            set_dims.p, set_dims.size(), nullptr, 0)));
                        for (ASR::expr_t* dv : dvars) {
                            ASR::call_arg_t dca;
                            dca.loc = loc;
                            dca.m_value = dv;
                            call_args.push_back(al, dca);
                        }
                    } else {
                        for (size_t di = 0; di < array_t->n_dims; di++) {
                            ASR::expr_t* sz = ASRUtils::EXPR(ASR::make_ArraySize_t(
                                al, loc, orig_arg_i,
                                ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                                    al, loc, static_cast<int64_t>(di + 1), idx_t)),
                                idx_t, nullptr));
                            ASR::call_arg_t dca;
                            dca.loc = loc;
                            dca.m_value = sz;
                            call_args.push_back(al, dca);
                        }
                    }
                }

                fast_body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(
                    al, loc, entry.second.first, entry.second.first,
                    call_args.p, call_args.size(), nullptr, false)));
                fast_body.push_back(al, ASRUtils::STMT(ASR::make_Return_t(al, loc)));

                prefix.push_back(al, ASRUtils::STMT(ASR::make_If_t(
                    al, loc, nullptr, all_contig,
                    fast_body.p, fast_body.size(), nullptr, 0)));

                if (fallback_sym != nullptr) {
                    Vec<ASR::call_arg_t> fb_args;
                    fb_args.reserve(al, original->n_args);
                    for (size_t i = 0; i < original->n_args; i++) {
                        ASR::call_arg_t ca;
                        ca.loc = original->m_args[i]->base.loc;
                        ca.m_value = original->m_args[i];
                        fb_args.push_back(al, ca);
                    }
                    prefix.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(
                        al, loc, fallback_sym, fallback_sym,
                        fb_args.p, fb_args.size(), nullptr, false)));
                    original->m_body = prefix.p;
                    original->n_body = prefix.size();
                } else {
                    Vec<ASR::stmt_t*> new_body;
                    new_body.reserve(al, prefix.size() + original->n_body);
                    for (size_t k = 0; k < prefix.size(); k++) {
                        new_body.push_back(al, prefix[k]);
                    }
                    for (size_t k = 0; k < original->n_body; k++) {
                        new_body.push_back(al, original->m_body[k]);
                    }
                    original->m_body = new_body.p;
                    original->n_body = new_body.size();
                }
            }
            current_scope = nullptr;
        }

        // A host-associated explicit-shape array is a descriptor view. The
        // dummy it is passed to is still a data pointer. Extract that pointer
        // here: the callee was not rewritten, so the call would otherwise
        // hand over the descriptor.
        template <typename T>
        void cast_descriptor_actual_to_data_pointer(T& x) {
            if( x.m_name == nullptr ) {
                return;
            }
            ASR::symbol_t* resolved = ASRUtils::symbol_get_past_external(x.m_name);
            if( !(ASR::is_a<ASR::Function_t>(*resolved) ||
                    ASR::is_a<ASR::StructMethodDeclaration_t>(*resolved) ||
                    ASR::is_a<ASR::Variable_t>(*resolved)) ) {
                return;
            }
            if( ASR::is_a<ASR::Variable_t>(*resolved) ) {
                ASR::ttype_t* var_type = ASR::down_cast<ASR::Variable_t>(resolved)->m_type;
                if( ASR::is_a<ASR::Pointer_t>(*var_type) ) {
                    var_type = ASR::down_cast<ASR::Pointer_t>(var_type)->m_type;
                }
                if( !ASR::is_a<ASR::FunctionType_t>(*var_type) ) {
                    return;
                }
            }
            ASR::FunctionType_t* ft = ASRUtils::get_FunctionType(x.m_name);
            for( size_t i = 0; i < x.n_args && i < ft->n_arg_types; i++ ) {
                if( x.m_args[i].m_value == nullptr ||
                        ASR::is_a<ASR::BufferCast_t>(*x.m_args[i].m_value) ) {
                    continue;
                }
                ASR::ttype_t* formal = ft->m_arg_types[i];
                if( formal == nullptr || ASRUtils::is_pointer(formal) ||
                        ASRUtils::is_allocatable(formal) ||
                        !ASRUtils::is_array(formal) ||
                        ASRUtils::extract_physical_type(formal) !=
                            ASR::array_physical_typeType::PointerArray ) {
                    continue;
                }
                ASR::ttype_t* actual = ASRUtils::expr_type(x.m_args[i].m_value);
                if( actual == nullptr || !ASRUtils::is_array(actual) ) {
                    continue;
                }
                ASR::ttype_t* actual_array = ASRUtils::type_get_past_allocatable(
                    ASRUtils::type_get_past_pointer(actual));
                if( !ASR::is_a<ASR::Array_t>(*actual_array) ||
                        ASR::down_cast<ASR::Array_t>(actual_array)->m_physical_type !=
                            ASR::array_physical_typeType::DescriptorArray ) {
                    continue;
                }
                ASR::ttype_t* cast_type = ASRUtils::duplicate_type(al, actual_array,
                    nullptr, ASR::array_physical_typeType::PointerArray, true);
                x.m_args[i].m_value = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                    al, x.m_args[i].m_value->base.loc, x.m_args[i].m_value,
                    ASR::array_physical_typeType::DescriptorArray,
                    ASR::array_physical_typeType::PointerArray, cast_type, nullptr));
            }
        }

        bool can_edit_call(ASR::call_arg_t* args, size_t n_args) {
            bool gpu_offload = pass_options.gpu_offload_metal || pass_options.gpu_offload_cuda;
            for ( size_t i = 0; i < n_args; i++ ) {
                if( args[i].m_value &&
                    ASRUtils::expr_type(args[i].m_value) &&
                    ASR::is_a<ASR::Pointer_t>(*
                        ASRUtils::expr_type(args[i].m_value)) ) {
                    if( gpu_offload ) {
                        return false;
                    }
                    ASR::expr_t* val = ASRUtils::get_past_array_physical_cast(args[i].m_value);
                    bool is_contig = false;
                    if( ASR::is_a<ASR::Var_t>(*val) ) {
                        ASR::symbol_t* s = ASRUtils::symbol_get_past_external(
                            ASR::down_cast<ASR::Var_t>(val)->m_v);
                        if( ASR::is_a<ASR::Variable_t>(*s) ) {
                            ASR::Variable_t* sv = ASR::down_cast<ASR::Variable_t>(s);
                            if( sv->m_contiguous_attr &&
                                sv->m_presence == ASR::presenceType::Required ) {
                                is_contig = true;
                            }
                        }
                    }
                    if( !is_contig ) {
                        return false;
                    }
                }
            }
            return true;
        }
        
        // Whether an argument is an array that may have a stride, such as an
        // assumed-shape dummy.
        bool has_strided_argument(ASR::call_arg_t* args, size_t n_args) {
            for( size_t i = 0; i < n_args; i++ ) {
                if( args[i].m_value == nullptr ) {
                    continue;
                }
                ASR::expr_t* val = ASRUtils::get_past_array_physical_cast(args[i].m_value);
                ASR::ttype_t* type = ASRUtils::expr_type(val);
                if( type == nullptr || !ASRUtils::is_array(type) ||
                        ASRUtils::is_allocatable(type) ||
                        ASRUtils::extract_physical_type(type) !=
                            ASR::array_physical_typeType::DescriptorArray ) {
                    continue;
                }
                if( ASR::is_a<ASR::Var_t>(*val) ) {
                    ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                        ASR::down_cast<ASR::Var_t>(val)->m_v);
                    if( ASR::is_a<ASR::Variable_t>(*sym) &&
                            ASR::down_cast<ASR::Variable_t>(sym)->m_contiguous_attr ) {
                        continue;
                    }
                }
                return true;
            }
            return false;
        }

        static bool is_struct_method_declaration(ASR::symbol_t* const sym){
            return ASR::is_a<ASR::StructMethodDeclaration_t>(*ASRUtils::symbol_get_past_external(sym));
        }

        template <typename T>
        void visit_Call(const T& x) {
            T& xx = const_cast<T&>(x);
            ASR::symbol_t* subrout_sym = x.m_name;
            bool is_external = ASR::is_a<ASR::ExternalSymbol_t>(*subrout_sym);
            subrout_sym = ASRUtils::symbol_get_past_StructMethodDeclaration(
                            ASRUtils::symbol_get_past_external(subrout_sym));
            auto inplace = v.proc2inplace.find(subrout_sym);
            if( inplace != v.proc2inplace.end() ) {
                // The callee kept its name and symbol, so only the arguments
                // have to grow.
                Vec<ASR::call_arg_t> new_args = construct_new_args(subrout_sym,
                    x.n_args, x.m_args, inplace->second.indices);
                xx.m_args = new_args.p;
                xx.n_args = new_args.size();
                return;
            }
            if( !can_edit_call(x.m_args, x.n_args)
                    && !is_struct_method_declaration(x.m_name) ) {
                cast_descriptor_actual_to_data_pointer(xx);
                not_to_be_erased.insert(subrout_sym);
                return ;
            }
            // In a statement, an argument with a stride is copied to contiguous
            // storage before the call. A declaration has no place for that
            // copy, as in `character(len=total(x)) :: s` with an assumed-shape
            // `x`, so the call keeps passing the descriptor.
            if( in_declaration && has_strided_argument(x.m_args, x.n_args) ) {
                not_to_be_erased.insert(subrout_sym);
                return;
            }
            // A call through a procedure pointer, a dummy procedure or an
            // interface body uses the descriptor ABI.
            if( v.proc2newproc.find(subrout_sym) == v.proc2newproc.end() ) {
                cast_descriptor_actual_to_data_pointer(xx);
                return;
            }

            // Don't transform calls dispatched through StructMethodDeclaration
            // (type-bound procedures). These may go through the vtable, which
            // is linkonce_odr and must be identical across all compilation
            // units. Since ____N versions are only created when function bodies
            // are available, the vtable would be inconsistent between units
            // that define vs. merely use the type.
            if (is_struct_method_declaration(x.m_name)) {
                cast_descriptor_actual_to_data_pointer(xx);
                not_to_be_erased.insert(subrout_sym);
                return;
            }

            ASR::symbol_t* new_func_sym = resolve_new_proc(subrout_sym);
            std::vector<size_t>& indices = v.proc2newproc[subrout_sym].second;
            Vec<ASR::call_arg_t> new_args = construct_new_args(subrout_sym, x.n_args, x.m_args, indices);

            {
                ASR::Function_t* new_func_ = ASR::down_cast<ASR::Function_t>(new_func_sym);
                size_t min_args = 0, max_args = 0;
                for( size_t i = 0; i < new_func_->n_args; i++ ) {
                    ASR::Var_t* arg = ASR::down_cast<ASR::Var_t>(new_func_->m_args[i]);
                    if( ASR::is_a<ASR::Variable_t>(*arg->m_v) &&
                        ASR::down_cast<ASR::Variable_t>(arg->m_v)->m_presence
                            == ASR::presenceType::Optional ) {
                        max_args += 1;
                    } else {
                        min_args += 1;
                        max_args += 1;
                    }
                }
                if( !(min_args <= new_args.size() &&
                    new_args.size() <= max_args) ) {
                    throw LCompilersException("Number of arguments in the new function call " +
                        std::string(ASRUtils::symbol_name(subrout_sym)) + " doesn't satisfy "
                        "min_args <= new_args.size() <= max_args, " + std::to_string(min_args) + " <= " +
                        std::to_string(new_args.size()) + " <= " + std::to_string(max_args));
                }
            }
            ASR::symbol_t* new_func_sym_ = new_func_sym;
            // Note: smd.m_proc is intentionally NOT updated (see
            // visit_StructMethodDeclaration). Calls through SMDs are skipped
            // earlier in this function so this code path is only reached for
            // non-SMD calls.
            if( is_external && !is_struct_method_declaration(x.m_name) ) { // Redirect ExternalSymbol to new fn symbol.
                ASR::ExternalSymbol_t* func_ext_sym = ASR::down_cast<ASR::ExternalSymbol_t>(x.m_name);
                std::string new_func_sym_name = std::string(ASRUtils::symbol_name(new_func_sym));
                ASR::symbol_t* existing_sym = current_scope->resolve_symbol(new_func_sym_name);
                if( existing_sym != nullptr ) {
                    ASR::symbol_t* existing_target = ASRUtils::symbol_get_past_external(existing_sym);
                    if( existing_target == new_func_sym ) {
                        new_func_sym_ = existing_sym;
                    } else {
                        // Name is occupied by an unrelated symbol (possibly in a
                        // parent scope). Create a unique alias for this external
                        // symbol in the scope it is added to.
                        new_func_sym_name = func_ext_sym->m_parent_symtab->get_unique_name(
                            new_func_sym_name, false);
                        existing_sym = nullptr;
                    }
                }
                if( existing_sym == nullptr ) {
                    new_func_sym_ = ASR::down_cast<ASR::symbol_t>(
                        ASR::make_ExternalSymbol_t(al, x.m_name->base.loc, func_ext_sym->m_parent_symtab,
                            s2c(al, new_func_sym_name), new_func_sym, func_ext_sym->m_module_name,
                            func_ext_sym->m_scope_names, func_ext_sym->n_scope_names,
                            ASRUtils::symbol_name(new_func_sym),
                            func_ext_sym->m_access));
                    func_ext_sym->m_parent_symtab->add_symbol(new_func_sym_name, new_func_sym_);
                }
            }
            xx.m_name = new_func_sym_;
            // m_name is the specialised callee: one integer extent follows
            // each assumed-shape dummy. m_original_name stays the procedure
            // the user wrote. Its dummy list is the Fortran signature the
            // runtime size check names and numbers.
            xx.m_original_name = subrout_sym;
            xx.m_args = new_args.p;
            xx.n_args = new_args.size();
        }

        // A GPU kernel is transformed in place, so the launch keeps
        // pointing at the same symbol and only has to hand over the extents
        // the kernel now takes as arguments.
        void visit_GpuKernelLaunch(const ASR::GpuKernelLaunch_t& x) {
            ASR::ASRPassBaseWalkVisitor<EditProcedureCallsVisitor>::visit_GpuKernelLaunch(x);
            auto it = v.proc2inplace.find(x.m_kernel);
            if( it == v.proc2inplace.end() ) {
                return;
            }
            std::vector<size_t>& indices = it->second.indices;
            Vec<ASR::call_arg_t> new_args;
            new_args.reserve(al, x.n_args);
            for( size_t i = 0; i < x.n_args; i++ ) {
                new_args.push_back(al, x.m_args[i]);
                if( std::find(indices.begin(), indices.end(), i) == indices.end() ) {
                    continue;
                }
                Vec<ASR::expr_t*> dim_vars;
                dim_vars.reserve(al, 2);
                get_dimensions(x.m_args[i].m_value, dim_vars, al);
                for( size_t j = 0; j < dim_vars.size(); j++ ) {
                    ASR::call_arg_t dim_arg;
                    dim_arg.loc = dim_vars[j]->base.loc;
                    dim_arg.m_value = dim_vars[j];
                    new_args.push_back(al, dim_arg);
                }
            }
            ASR::GpuKernelLaunch_t& xx = const_cast<ASR::GpuKernelLaunch_t&>(x);
            xx.m_args = new_args.p;
            xx.n_args = new_args.size();
        }

        void visit_TranslationUnit(const ASR::TranslationUnit_t &x) {
            SymbolTable* current_scope_copy = current_scope;
            current_scope = x.m_symtab;
            // Visit modules in dependency order so that struct member
            // transformations in a dependency are visible when processing
            // modules that use those structs (e.g. StructInstanceMember
            // references).
            std::vector<std::string> mod_order
                = ASRUtils::determine_module_dependencies(x);
            for (auto &name : mod_order) {
                ASR::symbol_t *sym = x.m_symtab->get_symbol(name);
                if (sym && ASR::is_a<ASR::Module_t>(*sym)) {
                    this->visit_symbol(*sym);
                }
            }
            for (auto &a : x.m_symtab->get_scope()) {
                if (!ASR::is_a<ASR::Module_t>(*a.second)) {
                    this->visit_symbol(*a.second);
                }
            }
            current_scope = current_scope_copy;
        }

        void visit_Program(const ASR::Program_t &x) {
            ASR::Program_t& xx = const_cast<ASR::Program_t&>(x);
            SymbolTable* current_scope_copy = current_scope;
            current_scope = x.m_symtab;
            for (auto &a : x.m_symtab->get_scope()) {
                if(!ASR::is_a<ASR::Function_t>(*a.second)){
                    this->visit_symbol(*a.second);
                }
            }
            for (auto &a : x.m_symtab->get_scope()) {
                if(ASR::is_a<ASR::Function_t>(*a.second)){
                    this->visit_symbol(*a.second);
                }
            }
            this->transform_stmts(xx.m_body, xx.n_body);
            current_scope = current_scope_copy;
        }

        void visit_Module(const ASR::Module_t &x) {
            SymbolTable* current_scope_copy = current_scope;
            current_scope = x.m_symtab;
            for (auto &a : x.m_symtab->get_scope()) {
                if(!ASR::is_a<ASR::Function_t>(*a.second)){
                    this->visit_symbol(*a.second);
                }
            }
            for (auto &a : x.m_symtab->get_scope()) {
                if(ASR::is_a<ASR::Function_t>(*a.second)){
                    this->visit_symbol(*a.second);
                }
            }
            current_scope = current_scope_copy;
        }

        void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
            ASR::ASRPassBaseWalkVisitor<EditProcedureCallsVisitor>::visit_SubroutineCall(x);
            visit_Call(x);
        }

        // A defined output procedure is called by its callback, whose call is
        // edited like any other. The binding keeps naming the procedure, so
        // the procedure is kept as well.
        void visit_dtio_binding(const ASR::dtio_binding_t& x) {
            not_to_be_erased.insert(ASRUtils::symbol_get_past_external(x.m_procedure));
        }

        void visit_FunctionCall(const ASR::FunctionCall_t& x) {
            ASR::ASRPassBaseWalkVisitor<EditProcedureCallsVisitor>::visit_FunctionCall(x);
            visit_Call(x);
        }

        void visit_Struct(const ASR::Struct_t &x) {
            ASR::ASRPassBaseWalkVisitor<EditProcedureCallsVisitor>::visit_Struct(x);
            // FINAL procedures are referenced by the type, rather than by
            // an explicit call. Keep their original descriptor interface for
            // finalization; a data-only specialization cannot replace it.
            for (size_t i = 0; i < x.n_member_functions; i++) {
                ASR::symbol_t* final_sym = x.m_symtab->parent->get_symbol(
                    x.m_member_functions[i]);
                if (final_sym) {
                    not_to_be_erased.insert(
                        ASRUtils::symbol_get_past_external(final_sym));
                }
            }
        }

        // A procedure named as a value (an actual argument, a pointer target
        // or c_funloc) is called through its descriptor entry, so keep it.
        void visit_Var(const ASR::Var_t &x) {
            keep(x.m_v);
        }

        // A procedure whose interface a procedure pointer or a dummy procedure
        // takes (`procedure(f)`) declares the type of that entity.
        void visit_Variable(const ASR::Variable_t &x) {
            if (x.m_type_declaration) {
                keep(x.m_type_declaration);
            }
            bool in_declaration_copy = in_declaration;
            in_declaration = true;
            ASR::ASRPassBaseWalkVisitor<EditProcedureCallsVisitor>::visit_Variable(x);
            in_declaration = in_declaration_copy;
        }

        void visit_FunctionType(const ASR::FunctionType_t &x) {
            bool in_declaration_copy = in_declaration;
            in_declaration = true;
            ASR::ASRPassBaseWalkVisitor<EditProcedureCallsVisitor>::visit_FunctionType(x);
            in_declaration = in_declaration_copy;
        }

        void keep(ASR::symbol_t* sym) {
            sym = ASRUtils::symbol_get_past_external(sym);
            if (v.proc2newproc.find(sym) != v.proc2newproc.end()) {
                not_to_be_erased.insert(sym);
            }
        }
};

/*
Since the above visitors have replaced procedure and calls to those procedures
with arrays as arguments, backends must not compile the descriptor originals:
WASM cannot accept or return arrays via descriptors. The original stays in
its symbol table as an abstract interface. A call's m_original_name points at
it, and ASR text resolves a symbol by the name in that table. Backends skip
an abstract interface and emit the specialised procedure only.
*/
class RemoveArrayByDescriptorProceduresVisitor : public PassUtils::PassVisitor<RemoveArrayByDescriptorProceduresVisitor>
{
    private:

        PassArrayByDataProcedureVisitor& v;
        std::set<ASR::symbol_t*>& not_to_be_erased;
        bool skip_removal;

        // With skip_removal set, only the descriptor originals that another
        // compilation unit or a later interactive cell could link to are
        // kept: module procedures and top-level external procedures. A
        // nested/inner procedure and a scope-local procedure cannot be
        // reached from outside. Compiler-generated helpers (intrinsic
        // lowerings such as `_lcompilers_Sum_...`) are top-level, but a later
        // unit regenerates its own copy instead of resolving an earlier one
        // by name, so keeping their descriptor original only inflates the
        // defining cell's IR.
        //
        // Provenance is structural first: a procedure written in the source
        // program carries the location of its defining name in
        // `m_start_name`, while a helper synthesized by an ASR pass or an
        // intrinsic lowering has no source name. A user is free to name a
        // procedure `_lcompilers_...`; it still has a `m_start_name` and its
        // descriptor original is kept, so a later cell can link to it.
        //
        // Callers can switch this mode on without supplying name metadata
        // (the unit tests exercise that path), so a procedure without a name
        // location is only dropped when its name is one the compiler itself
        // generates.
        static bool keep_for_a_later_unit(SymbolTable* scope,
                ASR::symbol_t* sym) {
            if (scope == nullptr || sym == nullptr) {
                return false;
            }
            if (!ASR::is_a<ASR::Function_t>(*sym)) {
                return false;
            }
            ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(sym);
            if (fn->m_start_name == nullptr
                    && ASRUtils::is_compiler_generated_name(fn->m_name)) {
                return false;
            }
            if (ASRUtils::is_tu_scope(scope)) {
                return true;
            }
            ASR::asr_t* owner = scope->asr_owner;
            if (owner != nullptr && ASR::is_a<ASR::symbol_t>(*owner)) {
                ASR::symbol_t* owner_sym = ASR::down_cast<ASR::symbol_t>(owner);
                return ASR::is_a<ASR::Module_t>(*owner_sym);
            }
            return false;
        }

        // Other object files can link only to a public external procedure with a body.
        static bool is_linkable_external_procedure(SymbolTable* scope,
                ASR::symbol_t* sym) {
            if (!ASRUtils::is_tu_scope(scope) || !ASR::is_a<ASR::Function_t>(*sym)) {
                return false;
            }
            ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(sym);
            if (fn->m_access == ASR::accessType::Private) {
                return false;
            }
            if (ASRUtils::get_FunctionType(fn)->m_deftype
                    != ASR::deftypeType::Implementation) {
                return false;
            }
            // Compiler-made helpers are not part of the link interface.
            return fn->m_start_name != nullptr
                || !ASRUtils::is_compiler_generated_name(fn->m_name);
        }

    public:

        RemoveArrayByDescriptorProceduresVisitor(Allocator& al_, PassArrayByDataProcedureVisitor& v_,
            std::set<ASR::symbol_t*>& not_to_be_erased_, bool skip_removal_=false):
            PassVisitor(al_, nullptr), v(v_), not_to_be_erased(not_to_be_erased_),
            skip_removal(skip_removal_) {}

        // Shouldn't be done because allocatable arrays when
        // assigned to array constants work fine in gfortran
        // and hence we will need calling the original function
        // and not the new one. WASM backend should be supporting
        // such cases for the following to be removed.
        template <typename T>
        void visit_Unit(const T& x) {
            T& xx = const_cast<T&>(x);
            current_scope = xx.m_symtab;

            std::vector<std::pair<std::string, ASR::symbol_t*>> to_be_erased;

            for( auto& item: current_scope->get_scope() ) {
                if (ASR::is_a<ASR::Function_t>(*item.second)) {
                    SymbolTable* current_scope_copy = current_scope;
                    visit_symbol(*item.second);
                    current_scope = current_scope_copy;
                }
                ASR::symbol_t* sym = item.second;
                if (ASR::is_a<ASR::ExternalSymbol_t>(*item.second)) {
                    sym = ASR::down_cast<ASR::ExternalSymbol_t>(item.second)->m_external;
                }
                if( v.proc2newproc.find(sym) != v.proc2newproc.end() ) {
                    LCOMPILERS_ASSERT(item.first == ASRUtils::symbol_name(item.second))
                    to_be_erased.push_back({item.first, sym});
                }
                if ( ASR::is_a<ASR::Module_t>(*item.second) ||
                    ASR::is_a<ASR::Program_t>(*item.second) ||
                    ASR::is_a<ASR::Function_t>(*item.second) ||
                    ASR::is_a<ASR::Struct_t>(*item.second) ||
                    ASR::is_a<ASR::Block_t>(*item.second) ||
                    ASR::is_a<ASR::AssociateBlock_t>(*item.second)) {
                    SymbolTable* current_scope_copy = current_scope;
                    visit_symbol(*item.second);
                    current_scope = current_scope_copy;
                }
            }

            {
                for (auto &item: to_be_erased) {
                    if (not_to_be_erased.find(item.second) != not_to_be_erased.end()) {
                        continue;
                    }
                    if ((skip_removal && keep_for_a_later_unit(
                            current_scope, item.second))
                            || is_linkable_external_procedure(
                            current_scope, item.second)) {
                        continue;
                    }
                    // The implementation of a separate module procedure in a
                    // submodule is the entry that its interface names, so it
                    // is never removed: callers outside the submodule reach
                    // it through that interface.
                    bool protect = false;
                    ASR::asr_t* owner = current_scope->asr_owner;
                    if (ASR::is_a<ASR::symbol_t>(*owner)) {
                        ASR::symbol_t* owner_sym = ASR::down_cast<ASR::symbol_t>(owner);
                        if (ASR::is_a<ASR::Module_t>(*owner_sym)) {
                            ASR::Module_t* mod = ASR::down_cast<ASR::Module_t>(owner_sym);
                            protect = declared_module_interface(current_scope->parent,
                                mod->m_parent_module, item.first) != nullptr;
                        }
                    }
                    if (!protect) {
                        // `item.second` is the procedure. A scope that only
                        // has an ExternalSymbol of that name still drops
                        // that symbol, as before. The procedure itself stays,
                        // as an abstract interface, in the scope that owns it.
                        if (current_scope->get_symbol(item.first) == item.second) {
                            retain_fortran_signature(item.second);
                        } else {
                            current_scope->erase_symbol(item.first);
                        }
                    }
                }
            }
        }

        void visit_TranslationUnit(const ASR::TranslationUnit_t& x) {
            // The earlier interactive cells' procedures were specialised
            // again in this cell; drop their descriptor originals the way
            // their own cell did.
            for (SymbolTable* s = x.m_symtab->parent; s != nullptr; s = s->parent) {
                if( ASRUtils::is_tu_scope(s) ) {
                    visit_Unit(*ASR::down_cast2<ASR::TranslationUnit_t>(s->asr_owner));
                }
            }
            visit_Unit(x);
        }

        void visit_Program(const ASR::Program_t& x) {
            visit_Unit(x);
        }

        void visit_Function(const ASR::Function_t& x) {
            visit_Unit(x);
        }

        void visit_Module(const ASR::Module_t& x) {
            if (x.m_intrinsic) {
                return ;
            }

            visit_Unit(x);
        }

        void visit_Struct(const ASR::Struct_t& x) {
            ASR::ASRPassBaseWalkVisitor<RemoveArrayByDescriptorProceduresVisitor>::visit_Struct(x);
            visit_Unit(x);
        }

        void visit_Block(const ASR::Block_t& x) {
            visit_Unit(x);
        }

        void visit_AssociateBlock(const ASR::AssociateBlock_t& x) {
            visit_Unit(x);
        }

        // Keep the Fortran dummy list under the name the user wrote, without
        // a body. m_original_name refers to this symbol by that name.
        void retain_fortran_signature(ASR::symbol_t *sym) {
            if (sym == nullptr || !ASR::is_a<ASR::Function_t>(*sym)) {
                return;
            }
            ASR::Function_t *fn = ASR::down_cast<ASR::Function_t>(sym);
            if (ASRUtils::is_abstract_interface(*fn)) {
                return;
            }
            ASR::FunctionType_t *ftype = ASRUtils::get_FunctionType(fn);
            fn->m_function_signature = ASRUtils::TYPE(
                ASRUtils::make_FunctionType_t_util(
                    al, ftype->base.base.loc, fn->m_args, fn->n_args,
                    fn->m_return_var, ftype->m_abi,
                    ASR::deftypeType::Interface, ftype->m_bindc_name,
                    ftype->m_elemental, ftype->m_pure, ftype->m_module,
                    ftype->m_inline, ftype->m_static, ftype->m_restrictions,
                    ftype->n_restrictions, ftype->m_is_restriction,
                    fn->m_symtab->parent, ftype->m_exec_space));
            if (fn->m_interface_body == nullptr) {
                fn->m_interface_body = al.make_new<ASR::interface_body_t>();
                fn->m_interface_body->loc = fn->base.base.loc;
            }
            fn->m_interface_body->m_abstract = true;
            fn->m_body = nullptr;
            fn->n_body = 0;
            fn->m_gpu = nullptr;
        }

        // Note: We intentionally do NOT update m_proc to the ____N version.
        // The vtable is linkonce_odr and must reference the original
        // (descriptor-based) functions so it stays identical across all
        // compilation units. We also mark the original function as
        // not-to-be-erased so it remains available for the vtable.
        void visit_StructMethodDeclaration(const ASR::StructMethodDeclaration_t &x){
            ASR::ASRPassBaseWalkVisitor<RemoveArrayByDescriptorProceduresVisitor>::visit_StructMethodDeclaration(x);
            ASR::symbol_t* proc = ASRUtils::symbol_get_past_external(x.m_proc);
            // Always protect SMD-referenced functions. For submodule
            // procedures, proc points to the parent module's interface
            // (not in proc2newproc), but the submodule's implementation
            // must still be kept so the vtable can reference it.
            not_to_be_erased.insert(proc);
        }
};

void pass_array_by_data(Allocator &al, ASR::TranslationUnit_t &unit,
                        const LCompilers::PassOptions& pass_options) {
    PassArrayByDataProcedureVisitor v(al, pass_options);
    {
        DeviceDescriptorDummies d;
        d.collect(unit);
        v.device_descriptor_dummies = std::move(d.kept);
    }
    v.visit_TranslationUnit(unit);
    EditProcedureVisitor e(v);
    e.visit_TranslationUnit(unit);
    std::set<ASR::symbol_t*> not_to_be_erased;
    EditProcedureCallsVisitor u(al, v, not_to_be_erased, pass_options);
    u.visit_TranslationUnit(unit);
    /*
        RemoveArrayByDescriptorProceduresVisitor turns original (descriptor-
        based) procedures that have been replaced by ____N versions into
        abstract interfaces. The name stays resolvable for m_original_name.
        It keeps public external procedures with a body, which other object files link
        to by name, and with skip_removal set (separate-compilation mode) also
        module procedures, which other compilation units may still reference.

        Note: StructMethodDeclaration.m_proc is intentionally NOT updated to
        point to the ____N version.  The vtable uses linkonce_odr linkage and
        must be identical across all compilation units.  Since ____N versions
        are only created when function bodies are available, updating the SMD
        would make the vtable inconsistent between submodules (which have the
        bodies) and other units that merely `use` the module.

        If separate compilation is enabled using `--separate-compilation`, then we don't
        drop the original ( unused ) procedures. This is for the module procedures where when
        loaded from other file transformation may or maynot take place and then while linking
        it shows missing symbol. There can be multiple reasons:

        1. Module procedure is transformed in current file but not in the other file. -- this approach fixes it.
            a. Function `get_midpoints(A, B)` where A(:) and B(:) are arrays, get transformed in current file, but
               in other file, it got called as `print *, get_midpoints(A(1:3), b(1:3))`, LFortran treats these as
               pointers and hence doesn't transform it.
        2. Module procedure is not transformed in current file but is done in other file -- very less prone to happen.
            a. For the functions where reshape is used over Function arguments, it is not transformed in current file but
               in other file it is transformed as these routines are marked as external ( meaning n_body = 0 ).
    */
    RemoveArrayByDescriptorProceduresVisitor x(al, v, not_to_be_erased,
        pass_options.skip_removal_of_unused_procedures_in_pass_array_by_data);
    x.visit_TranslationUnit(unit);
    // Keep exported descriptor signatures and vtable identities unchanged.
    // The usual call conversion and later temporary pass provide the same
    // runtime contiguity checks/copy-in as at an ordinary data-ABI call site.
    if (pass_options.supports_descriptor_entry_wrappers) {
        u.wrap_descriptor_entries();
        if (pass_options.fast) {
            u.prepend_contiguous_dispatch_for_descriptor_entries();
        }
    }
    PassUtils::UpdateDependenciesVisitor y(al);
    y.visit_TranslationUnit(unit);
}

} // namespace LCompilers
