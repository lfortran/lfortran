#ifndef LFORTRAN_ASR_TO_GPU_C_H
#define LFORTRAN_ASR_TO_GPU_C_H

#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/c_cpp_keywords.h>
#include <libasr/codegen/gpu_utils.h>
#include <libasr/pass/gpu_kernel_abi.h>
#include <libasr/pass/gpu_offload_array_reduction.h>
#include <libasr/pass/gpu_device_struct_storage.h>
#include <libasr/pass/gpu_offload_designator.h>
#include <libasr/pass/gpu_wide_loads.h>
#include <libasr/pass/gpu_vector_lanes.h>
#include <libasr/codegen/gpu_symbol_map.h>
#include <libasr/codegen/c_utils.h>
#include <libasr/codegen/c_loop_control.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/string_utils.h>
#include <libasr/pass/intrinsic_functions.h>
#include <libasr/pass/intrinsic_function_registry.h>

#include <limits>
#include <sstream>
#include <map>
#include <set>
#include <vector>

// The device code generator shared by every GPU dialect. `ASRToGpuCVisitor`
// carries the Fortran semantics; a dialect supplies only the spellings that
// genuinely differ between shading languages, as static members of the type
// the template is instantiated with.

namespace LCompilers {

// An extended type is laid out with the parent type as its first field, the
// same way the LLVM backend lays it out, so that a struct copied to the
// device keeps identical member offsets on both sides. This is the name of
// that field in the generated device source.
static const char *gpu_parent_field = "__parent";

// Number of parent-field hops from `st` up to the type that declares
// `member_name`, or -1 when no type in the chain declares it.
static int struct_parent_depth(ASR::Struct_t *st,
        const std::string &member_name) {
    int depth = 0;
    std::set<ASR::Struct_t*> seen;
    while (st != nullptr) {
        if (!seen.insert(st).second) break;
        if (st->m_symtab->get_symbol(member_name)) return depth;
        if (!st->m_parent) break;
        ASR::symbol_t *parent = ASRUtils::symbol_get_past_external(
            st->m_parent);
        if (!ASR::is_a<ASR::Struct_t>(*parent)) break;
        st = ASR::down_cast<ASR::Struct_t>(parent);
        depth++;
    }
    return -1;
}

class GpuMathHelperScanner : public ASR::BaseWalkVisitor<GpuMathHelperScanner> {
public:
    bool needs_erf = false;
    bool needs_erfc = false;
    bool needs_erfc_scaled = false;
    bool needs_erfc_scaled_f64 = false;
    void need_erfc_scaled(ASR::ttype_t *type) {
        if (ASRUtils::extract_kind_from_ttype_t(type) == 8) {
            needs_erfc_scaled_f64 = true;
        } else {
            needs_erfc_scaled = true;
        }
    }
    bool needs_lane_reduce = false;
    void visit_GpuLaneReduce(const ASR::GpuLaneReduce_t &x) {
        needs_lane_reduce = true;
        ASR::BaseWalkVisitor<GpuMathHelperScanner>::visit_GpuLaneReduce(x);
    }
    void visit_GpuLaneBroadcast(const ASR::GpuLaneBroadcast_t &x) {
        needs_lane_reduce = true;
        ASR::BaseWalkVisitor<GpuMathHelperScanner>::visit_GpuLaneBroadcast(x);
    }
    bool needs_wide_load = false;
    void visit_GpuWideLoad(const ASR::GpuWideLoad_t &x) {
        needs_wide_load = true;
        ASR::BaseWalkVisitor<GpuMathHelperScanner>::visit_GpuWideLoad(x);
    }
    void visit_GpuLaneBarrier(const ASR::GpuLaneBarrier_t &x) {
        needs_lane_reduce = true;
        ASR::BaseWalkVisitor<GpuMathHelperScanner>::visit_GpuLaneBarrier(x);
    }
    bool needs_reduce_combine = false;
    void visit_GpuReduceCombine(const ASR::GpuReduceCombine_t &x) {
        needs_reduce_combine = true;
        ASR::BaseWalkVisitor<GpuMathHelperScanner>::visit_GpuReduceCombine(x);
    }
    // The type of an integer power device code computes, by kind.
    std::map<int64_t, ASR::ttype_t*> integer_power_types;
    void visit_IntegerBinOp(const ASR::IntegerBinOp_t &x) {
        if (x.m_op == ASR::binopType::Pow) {
            integer_power_types.emplace(
                ASRUtils::extract_kind_from_ttype_t(x.m_type), x.m_type);
        }
        ASR::BaseWalkVisitor<GpuMathHelperScanner>::visit_IntegerBinOp(x);
    }
    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        std::string fn_name(ASRUtils::symbol_name(
            ASRUtils::symbol_get_past_external(x.m_name)));
        if (fn_name.find("_lcompilers_erf_") == 0) {
            needs_erf = true;
        } else if (fn_name.find("_lcompilers_erfc_scaled_") == 0) {
            need_erfc_scaled(x.m_type);
        } else if (fn_name.find("_lcompilers_erfc_") == 0) {
            needs_erfc = true;
        }
        ASR::BaseWalkVisitor<GpuMathHelperScanner>::visit_FunctionCall(x);
    }
    void visit_IntrinsicElementalFunction(
            const ASR::IntrinsicElementalFunction_t &x) {
        using IEF = ASRUtils::IntrinsicElementalFunctions;
        if (x.m_intrinsic_id == static_cast<int64_t>(IEF::Erf)) {
            needs_erf = true;
        } else if (x.m_intrinsic_id == static_cast<int64_t>(IEF::Erfc)) {
            needs_erfc = true;
        } else if (x.m_intrinsic_id == static_cast<int64_t>(IEF::ErfcScaled)) {
            need_erfc_scaled(x.m_type);
        }
        ASR::BaseWalkVisitor<GpuMathHelperScanner>::
            visit_IntrinsicElementalFunction(x);
    }
};

// Returns true if `name` is a lowered intrinsic whose FunctionCall is
// intercepted by the device codegen and replaced with a native device
// equivalent.  These must NOT be emitted as device helper functions
// because their bodies call _lfortran_* runtime symbols unavailable on GPU.
inline bool is_gpu_intercepted_intrinsic(const std::string &name) {
    static const char *prefixes[] = {
        "_lcompilers_real_",
        "_lcompilers_dble_",
        "_lcompilers_int_",
        "_lcompilers_nint_",
        "_lcompilers_anint_",
        "_lcompilers_aint_",
        "_lcompilers_sqrt_",
        "_lcompilers_abs_",
        "_lcompilers_sin_",
        "_lcompilers_cos_",
        "_lcompilers_exp_",
        "_lcompilers_erf_",
        "_lcompilers_erfc_",
        "_lcompilers_mod_",
        "_lcompilers_optimization_mod_",
        "_lcompilers_min_",
        "_lcompilers_min0_",
        "_lcompilers_max_",
        "_lcompilers_max0_",
        "_lcompilers_merge_",
    };
    for (const char *p : prefixes) {
        if (name.find(p) == 0) {
            return true;
        }
    }
    return false;
}

// Whether an exit or a cycle of the loop named `name` is in a loop of the
// statements walked, so that it leaves that inner loop on its way out.
class GpuLeavesThroughLoop
        : public ASRUtils::BlockBodyWalkVisitor<GpuLeavesThroughLoop> {
public:
    const std::string name;
    size_t depth = 0;
    bool found = false;

    explicit GpuLeavesThroughLoop(const char *name_) : name(name_) {}

    void leave(const char *target) {
        if (depth > 0 && target != nullptr && name == target) found = true;
    }

    void visit_Exit(const ASR::Exit_t &x) { leave(x.m_stmt_name); }

    void visit_Cycle(const ASR::Cycle_t &x) { leave(x.m_stmt_name); }

    void visit_DoLoop(const ASR::DoLoop_t &x) {
        depth++;
        BlockBodyWalkVisitor::visit_DoLoop(x);
        depth--;
    }

    void visit_WhileLoop(const ASR::WhileLoop_t &x) {
        depth++;
        BlockBodyWalkVisitor::visit_WhileLoop(x);
        depth--;
    }

    void visit_DoConcurrentLoop(const ASR::DoConcurrentLoop_t &x) {
        depth++;
        BlockBodyWalkVisitor::visit_DoConcurrentLoop(x);
        depth--;
    }
};

template <typename D>
class ASRToGpuCVisitor
{
public:
    std::stringstream src;
    int indent_level;
    CompilerOptions &co;
    SymbolTable *active_scope = nullptr;

    // VLA info collected during kernel signature generation,
    // used by the BlockCall handler to emit device pointer offsets.
    std::vector<GpuVlaWorkspace> current_vla_infos;

    // The result variable of the device function being emitted, which a
    // RETURN inside it hands back. Empty inside a kernel, which returns
    // nothing.
    std::string current_return_name;

    // The kernel being emitted, so that a workspace extent can be read
    // through the names the kernel binds.
    ASR::stmt_t **current_kernel_body = nullptr;
    size_t current_kernel_n_body = 0;

    // True while a per-thread workspace extent is being rendered. A name
    // the kernel body binds stands for its value there, wherever in the
    // expression it appears -- including inside a node this file renders
    // through `visit_expr`, such as the declared extent an `ArraySize` of
    // another local array reduces to.
    bool in_workspace_extent = false;
    // The names currently being expanded, so a binding that reaches itself
    // stops rather than recursing forever.
    std::set<ASR::symbol_t*> workspace_extent_expanding;

    // The value a kernel-body name stands for, when the body defines that
    // integer scalar exactly once, or nullptr when it does not.
    ASR::expr_t* workspace_extent_binding(ASR::symbol_t *sym) {
        sym = ASRUtils::symbol_get_past_external(sym);
        if (sym == nullptr) return nullptr;
        if (workspace_extent_expanding.count(sym)) return nullptr;
        return gpu_local_scalar_binding(sym, current_kernel_body,
            current_kernel_n_body);
    }

    // Render `bound` in place of the name `sym`, guarding against a cycle.
    void emit_workspace_binding(ASR::symbol_t *sym, ASR::expr_t *bound) {
        sym = ASRUtils::symbol_get_past_external(sym);
        workspace_extent_expanding.insert(sym);
        emit_workspace_extent(bound);
        workspace_extent_expanding.erase(sym);
    }

    // Render one extent of an array the scope declares in thread memory.
    // The declaration is emitted on entry to the scope, ahead of the
    // statements that give the scope's own names their values, so a name
    // that stands for one value -- an ASSOCIATE selector, once the
    // construct is spliced in -- is rendered as the value it is bound to.
    //
    // The extent is written by the ordinary expression lowering, under
    // that rule: substituting a bound name is what the rule *is*, and the
    // `Var` case applies it wherever the name appears, however deeply it
    // is nested. Walking the expression a second time here only gave the
    // two walks a chance to disagree -- and they did, over how a negation
    // is parenthesised, over an explicit conversion the second walk
    // dropped, and over whether a name being indexed as an array may stand
    // for an integer at all.
    //
    // An array backed by a workspace buffer is not sized here: the host
    // evaluated the one derivation of that extent before the launch and
    // handed the value over as a kernel parameter, which workspace_dim_str()
    // names.
    void emit_workspace_extent(ASR::expr_t *e) {
        bool outer = in_workspace_extent;
        in_workspace_extent = true;
        visit_expr(e);
        in_workspace_extent = outer;
    }

    // The element count of an array backed by a workspace: the product of
    // its extents, as the shader spells them. Empty when the shader cannot
    // spell one of them.
    std::string workspace_extent_str(const GpuVlaWorkspace &ws) {
        std::string out;
        for (size_t d = 0; d < ws.dims.size(); d++) {
            std::string one = workspace_dim_str(ws.var, d);
            if (one.empty()) return "";
            out = out.empty() ? one : out + " * " + one;
        }
        return out;
    }

    // The thread's slice of the workspace, or nullptr when the array is
    // empty or not allocated. The slice starts at the thread's index (the
    // iteration's, for the lanes of an iteration, which share its slice)
    // times the slice size, which is multiplied in 64 bits whatever the dialect's
    // kind for element offsets: one thread's slice is an array the kernel
    // indexes in that kind, but the slices of all threads together hold
    // more than 2**32 elements of a buffer with modest slices and many
    // threads (#15380). The extents of the slice multiply that 64-bit
    // product one at a time, so a slice of several extents is counted in
    // 64 bits too.
    std::string workspace_pointer_str(const GpuVlaWorkspace &ws) {
        std::string slice = workspace_slice_str(ws);
        std::string active = "((" + slice + ") > 0";
        if (ws.allocation_parameter) {
            active += " && (";
            if (!ws.allocation_on_true) active += "!";
            active += ASRUtils::symbol_name(ws.allocation_parameter);
            active += ")";
        }
        return active + ") ? (" + gpu_workspace_buffer_name(ws.buffer_index) +
            " + ((" + gpu_offset_type(8) + ")" + (kernel_has_lanes()
                ? dialect.lane_global_thread_id() : dialect.global_thread_id())
            + ") * " + slice + ") : nullptr";
    }

    // The element count of one thread's slice of a workspace, which the
    // host sized the buffer by. It is the array's own element count unless
    // an extent changes from thread to thread: every slice then has room
    // for the largest one, and the thread uses the leading part of it.
    std::string workspace_slice_str(const GpuVlaWorkspace &ws) {
        std::string out;
        for (const GpuVlaDim &dim : ws.dims) {
            std::string one = dim.is_constant
                ? std::to_string(dim.constant_value)
                : ASRUtils::symbol_name(dim.extent_parameter);
            out = out.empty() ? one : out + " * " + one;
        }
        return out;
    }

    // The extent of one dimension of an array backed by a workspace, as the
    // shader spells it, or "" when the array has no workspace.
    std::string workspace_dim_str(ASR::symbol_t *variable, size_t d) {
        for (const GpuVlaWorkspace &ws : current_vla_infos) {
            if (ws.var != variable) continue;
            if (d >= ws.dims.size()) return "";
            const GpuVlaDim &dim = ws.dims[d];
            if (dim.is_constant) return std::to_string(dim.constant_value);
            LCOMPILERS_ASSERT(dim.extent_parameter != nullptr);
            // Written over the kernel's parameters and the thread index
            // alone, so it means the same wherever the kernel reads it.
            if (dim.per_thread) {
                return "(" + expr_str(dim.source_extent) + ")";
            }
            return ASRUtils::symbol_name(dim.extent_parameter);
        }
        return "";
    }

    std::string workspace_dim_str(const std::string &name, size_t d) {
        return workspace_dim_str(active_scope
            ? active_scope->resolve_symbol(name) : nullptr, d);
    }

    // The names whose workspace size is being rendered, so a workspace
    // whose extent reads its own size stops rather than recursing.
    std::set<ASR::symbol_t*> workspace_size_expanding;

    // The element count a `size(t)` inside another workspace's extent
    // stands for, or "" when `t` has no workspace of its own. The cached
    // allocate-size string cannot be used there: it is rendered for the
    // body, where the block's own scalars already hold their values, and
    // a workspace pointer is computed on entry to the block, ahead of the
    // statements that give them those values. Asking the workspace itself
    // renders the extent under the same rule the pointer is under.
    std::string workspace_size_str(const std::string &name,
            ASR::expr_t *dim) {
        ASR::symbol_t *variable = active_scope
            ? active_scope->resolve_symbol(name) : nullptr;
        if (!variable || workspace_size_expanding.count(variable)) return "";
        size_t n_dims = 0;
        bool found = false;
        for (const GpuVlaWorkspace &ws : current_vla_infos) {
            if (ws.var != variable) continue;
            n_dims = ws.dims.size();
            found = true;
            break;
        }
        if (!found || n_dims == 0) return "";
        size_t begin = 0, end = n_dims;
        if (dim != nullptr) {
            int64_t d;
            if (!try_eval_int_constant(dim, d) || d < 1
                    || (size_t)d > n_dims) {
                return "";
            }
            begin = (size_t)d - 1;
            end = begin + 1;
        }
        workspace_size_expanding.insert(variable);
        std::string out;
        for (size_t d = begin; d < end; d++) {
            std::string one = workspace_dim_str(variable, d);
            if (one.empty()) { out = ""; break; }
            out = out.empty() ? one : "(" + out + " * " + one + ")";
        }
        workspace_size_expanding.erase(variable);
        return out;
    }

    // Write out one derived extent. The shape comes from the derivation
    // itself, so the shader cannot spell a different formula than the one
    // the host sized the buffer by; only a leaf is written through the ASR
    // node it came from, in the names the kernel binds.
    void emit_derived_extent(const GpuExtent &e) {
        switch (e.kind) {
            case GpuExtentKind::None: {
                src << "/* unsupported extent */";
                break;
            }
            case GpuExtentKind::Constant: {
                // A folded constant is written through its node, so that a
                // named constant keeps the kind it was declared with; a
                // literal the derivation introduced has no node.
                if (e.expr != nullptr) {
                    visit_expr(e.expr);
                } else {
                    src << e.int_value;
                }
                break;
            }
            case GpuExtentKind::BinOp: {
                if (e.binop == ASR::binopType::Pow) {
                    src << "(int)pow((float)(";
                    emit_derived_extent(e.children[0]);
                    src << "), (float)(";
                    emit_derived_extent(e.children[1]);
                    src << "))";
                } else if (e.binop == ASR::binopType::LBitRShift) {
                    // A logical right shift: see visit of IntegerBinOp.
                    src << "((int)((unsigned int)(";
                    emit_derived_extent(e.children[0]);
                    src << ") >> (";
                    emit_derived_extent(e.children[1]);
                    src << ")))";
                } else {
                    src << "(";
                    emit_derived_extent(e.children[0]);
                    src << " " << binop_str(e.binop) << " ";
                    emit_derived_extent(e.children[1]);
                    src << ")";
                }
                break;
            }
            case GpuExtentKind::Neg: {
                src << "(-";
                emit_derived_extent(e.children[0]);
                src << ")";
                break;
            }
            case GpuExtentKind::Compare: {
                src << "(";
                emit_derived_extent(e.children[0]);
                src << " " << cmpop_str(e.cmpop) << " ";
                emit_derived_extent(e.children[1]);
                src << ")";
                break;
            }
            case GpuExtentKind::Select: {
                src << "((";
                emit_derived_extent(e.children[0]);
                src << ") ? (";
                emit_derived_extent(e.children[1]);
                src << ") : (";
                emit_derived_extent(e.children[2]);
                src << "))";
                break;
            }
            case GpuExtentKind::Max: {
                src << "(((";
                emit_derived_extent(e.children[0]);
                src << ") > (";
                emit_derived_extent(e.children[1]);
                src << ")) ? (";
                emit_derived_extent(e.children[0]);
                src << ") : (";
                emit_derived_extent(e.children[1]);
                src << "))";
                break;
            }
            case GpuExtentKind::Product: {
                src << "(";
                for (size_t i = 0; i < e.children.size(); i++) {
                    if (i > 0) src << " * ";
                    emit_derived_extent(e.children[i]);
                }
                src << ")";
                break;
            }
            default: {
                // Every other kind is a leaf: the node it was derived from
                // is what the shader writes it as.
                if (e.expr == nullptr) {
                    src << "/* unsupported extent */";
                    break;
                }
                src << "(";
                visit_expr(e.expr);
                src << ")";
                break;
            }
        }
    }

    // The extent one range subscript of a section spans, as the shader
    // spells it. What that extent *is* was settled once, by
    // gpu_range_extent_of(); this only writes that one answer out.
    void emit_section_range_extent(ASR::array_index_t *range) {
        emit_derived_extent(gpu_device_range_extent(range));
    }

    // The element count a section spans: the product of the extents of its
    // range subscripts, whatever the scalar subscripts alongside them are.
    // Writes nothing when `e` names no range in the dimension asked for.
    void emit_section_extent(ASR::expr_t *e, ASR::expr_t *dim) {
        bool first = true;
        for (ASR::array_index_t *range : gpu_section_extent_ranges(e, dim)) {
            if (!first) src << " * ";
            first = false;
            emit_section_range_extent(range);
        }
    }

    // That same count as a string, for the callers that cache it rather
    // than write it where they stand.
    std::string section_extent_str(ASR::expr_t *e, ASR::expr_t *dim) {
        std::stringstream save;
        save << src.str();
        src.str("");
        emit_section_extent(e, dim);
        std::string out = src.str();
        src.str("");
        src << save.str();
        return out;
    }

    // The element count of a local pointer associated with a section,
    // rendered again from the section itself rather than from the cached
    // string, so that a name the block binds stands for its value. Used
    // only while a per-thread workspace extent is being rendered, where
    // the cached string would name a scalar that has no value yet.
    std::string associated_section_size_str(const std::string &name,
            ASR::expr_t *dim) {
        auto it = array_size_source_expr.find(name);
        if (it == array_size_source_expr.end()) return "";
        return section_extent_str(it->second, dim);
    }

    // Maps array parameter names to their synthesized size parameter
    // names within the current function being emitted. Populated by
    // emit_function_def for DescriptorArray parameters and consumed
    // by visit_expr when emitting ArraySize.
    std::map<std::string, std::string> func_array_size_params;

    // The lower bound of each dimension of an array whose type does not
    // carry it, keyed as a per-dimension extent of func_array_size_params
    // is (see dim_size_key): an allocatable component of a derived-type
    // argument, `key` "var.member", and a name bound to one. A dimension
    // with no entry starts at one.
    std::map<std::string, std::string> func_array_lb_params;

    // Maps "struct_var.member" to the device-pointer parameter name
    // for allocatable array members passed alongside the struct. Holds a
    // scalar struct argument's components and a device function's own
    // parameters; an array-of-struct argument's components come from the
    // layout instead, in struct_components.
    std::map<std::string, std::string> func_array_data_params;

    // The layout of the kernel whose arguments are currently bound, the
    // one `emit_kernel_signature` wrote the parameter list from.
    const ASR::gpu_kernel_layout_t *current_kernel_layout = nullptr;
    // The lanes every launch gives an iteration of the kernel being written
    // (kernel_fixed_lanes), or zero.
    int64_t current_fixed_lanes = 0;

    // A loop of the device code being written, innermost last. `leave`
    // names the variable an exit (1) or a cycle (2) of the loop sets when
    // it comes from a loop inside it, which breaks out of the loops in
    // between first; it is empty when no such exit or cycle exists.
    struct GpuLoopFrame {
        const char *name;
        std::string leave;
    };
    std::vector<GpuLoopFrame> loop_frames;
    size_t leave_count = 0;

    // How the signature spelled a layout entry. The body asks the layout
    // for the name rather than rebuilding it, so the two halves cannot
    // disagree about what a parameter is called.
    std::string kernel_parameter(
            const ASR::gpu_kernel_argument_t *argument) const {
        LCOMPILERS_ASSERT(current_kernel_layout != nullptr);
        return gpu_argument_name(*argument, *current_kernel_layout);
    }

    // How the kernel layout hands over the allocatable array components of
    // an array-of-struct argument, found by the array and the component
    // rather than by the name the two are spelled into.
    GpuComponentMap struct_components{&active_scope};

    // The scalar the kernel layout hands over for one dimension's extent
    // of an array argument whose type states no extent of its own.
    GpuExtentArgumentMap array_extent_params{&active_scope};

    // The device buffer holding an allocatable array component of a
    // struct. `argument` is what the layout has to say -- an
    // array-of-struct argument's components are described there -- and
    // `key` is the "<struct>.<component>" the rest is still tracked by:
    // a scalar struct argument's components, and the parameters a device
    // function declares for its own struct dummies.
    bool struct_member_data_param(
            const GpuComponentLayout *component,
            const std::string &key, std::string &parameter) {
        if (component) {
            parameter = kernel_parameter(component->data);
            return true;
        }
        auto it = func_array_data_params.find(key);
        if (it == func_array_data_params.end()) return false;
        parameter = it->second;
        return true;
    }

    // The entry of a "<struct>.<component>" table that describes component
    // `member`, when the struct half of the key is not the name this
    // argument is spelled with. Both tables are keyed by the name the
    // parameters were registered under, and a struct reaching a callee
    // under another spelling has no exact key to look up, so the component
    // is matched on its own.
    //
    // That is only an answer while one struct in scope has such a
    // component. Where several do, the component name alone does not say
    // which buffer this argument is, and handing over whichever the map
    // happened to order first is how a kernel reads another variable's
    // elements and says nothing. Refuse instead.
    const std::string* component_entry_by_member(
            const std::map<std::string, std::string> &table,
            const std::string &member, const std::string &what,
            const Location &loc) {
        const std::string suffix = "." + member;
        const std::string *found = nullptr;
        std::string owner, other;
        for (auto &entry : table) {
            if (entry.first.size() < suffix.size()) continue;
            if (entry.first.compare(entry.first.size() - suffix.size(),
                    suffix.size(), suffix) != 0) {
                continue;
            }
            if (found != nullptr) {
                other = entry.first.substr(
                    0, entry.first.size() - suffix.size());
                throw CodeGenError("gpu offload: the " + what + " of the "
                    "component `" + member + "` cannot be told apart here: "
                    "it could be the one of `" + owner + "` or of `" + other
                    + "`, and a gpu kernel handed the wrong one would read "
                    "another variable's elements", loc);
            }
            found = &entry.second;
            owner = entry.first.substr(
                0, entry.first.size() - suffix.size());
        }
        return found;
    }

    // Tracks local struct variables that were assigned from an element
    // of an array-of-struct. Maps local_var_name -> (array_name, index_expr_string).
    // Used by emit_struct_member_data_ptrs/sizes to offset into flat buffers.
    std::map<std::string, std::pair<std::string, std::string>> struct_from_array_elem;

    // How a variable reaches the device code is a property of the
    // variable, for the same reason its address space is: a spliced
    // routine's local can be spelled like a dummy of the routine it was
    // spliced into.

    // Allocatable out parameters of the current inline function, emitted
    // as thread pointers. The Assignment handler dereferences them.
    std::set<ASR::symbol_t*> alloc_pointer_params;

    // Array parameters of the current inline function emitted as thread
    // pointers (thread T*). The Assignment handler copies element by
    // element into them for a whole-array assignment.
    std::set<ASR::symbol_t*> func_array_params;

    // Local Allocatable(Array) variables of the current kernel that were
    // declared as fixed-size arrays. Used to:
    // - skip '&' prefix in SubroutineCall (array decays to pointer)
    // - emit element-by-element copy in assignments
    std::set<ASR::symbol_t*> local_alloc_arrays;

    // Maps local allocatable variable names to their computed total
    // element count, determined by pre-scanning Allocate statements
    // in the kernel's inline functions.
    GpuSymbolMap<int64_t> alloc_array_sizes{&active_scope};

    // Maps local allocatable variable names to device C expression strings
    // for runtime-dependent allocation sizes that cannot be resolved to
    // compile-time constants.
    GpuSymbolMap<std::string> alloc_array_size_exprs{&active_scope};
    // The array expression a local pointer was associated with, kept
    // beside the size string above. The string is rendered for use in the
    // body, where the block's own scalars already hold their values; a
    // per-thread workspace pointer is computed on entry to the block,
    // ahead of the statements that bind them, so an extent read there is
    // rendered again from this expression under the workspace rule.
    GpuSymbolMap<ASR::expr_t*> array_size_source_expr{&active_scope};

    // Maps pointer-to-section variable names to the device C expression
    // string for the section size, set when processing Associate stmts
    // that point into array sections.
    GpuSymbolMap<std::string> ptr_section_sizes{&active_scope};

    // The same, one entry per ranged dimension, for a routine that needs the
    // section's extents rather than its total size.
    GpuSymbolMap<std::vector<std::string>> ptr_section_dim_sizes{&active_scope};

    // Which address space a variable lives in is a property of the
    // variable, not of what it is called: a routine spliced into a kernel
    // brings locals of its own, and one of them may be spelled like a
    // kernel argument without being one. So these four are sets of the
    // variables themselves.

    // Pointer variables associated with local (thread-space) arrays
    // rather than with device buffer arrays.
    std::set<ASR::symbol_t*> ptr_to_local_alloc;

    // The kernel's arguments: the device buffer parameters, which
    // distinguish device-space arrays from thread-local ones.
    std::set<ASR::symbol_t*> kernel_arg_vars;

    // Allocatable arrays of Block scopes with non-constant dimensions
    // (VLA workspaces). These are backed by device buffers and must keep
    // device address space.
    std::set<ASR::symbol_t*> vla_workspace_vars;

    // Allocatable arrays of kernel/block scope that are NOT kernel args
    // and NOT VLA workspaces. These are emitted as fixed-size
    // thread-local arrays, so the prescan treats them as thread-space
    // when it tracks pointers.
    std::set<ASR::symbol_t*> prescan_local_allocs;

    // Tracks function names already emitted across all kernels in the
    // current translation unit, preventing duplicate definitions when
    // multiple kernels call the same module function.
    std::set<ASR::Function_t*> emitted_funcs;

    // True when emitting an inline function body (not a kernel body).
    // Used to suppress array buffer indexing logic that only applies
    // to kernel-level device buffer parameters.
    bool in_inline_function = false;

    // When >= 0, array/pointer Var nodes should be indexed with this
    // element index in visit_expr. Used for element-wise array
    // operations (comparisons, etc.) inside assignment loops.
    int64_t array_elem_index = -1;
    // When non-empty, array/pointer Var nodes use this runtime expression
    // string as the index (e.g., a loop variable name).
    std::string array_elem_index_var;

    // The buffer parameters of the kernel being emitted, in the order the
    // host runtime binds them. A dialect epilogue reads this back.
    std::vector<GpuKernelParam> kernel_params;

    // What the kernel being emitted declares ahead of its body, which it
    // writes once the body shows which of them it refers to.
    std::vector<GpuDeclaration> kernel_declarations;

    // The spellings this instantiation emits. It is a value rather than a
    // set of static members so that a dialect can carry per-invocation state,
    // such as whether the CUDA backend is emitting for the CPU emulation.
    D dialect;

    ASRToGpuCVisitor(CompilerOptions &co_, const D &dialect_ = D())
        : indent_level(0), co(co_), dialect(dialect_) {}

    // The pointer qualifier for a memory space, followed by the separator
    // the spelling needs. A dialect whose global memory needs no qualifier
    // contributes nothing at all.
    std::string space_prefix(ASR::memory_spaceType space) {
        std::string qualifier = dialect.addr_space(space);
        if (qualifier.empty()) return qualifier;
        return qualifier + " ";
    }

    // The pointer qualifier for the device's global memory, where every
    // buffer the host binds to a kernel lives.
    std::string global_prefix() {
        return space_prefix(ASR::memory_spaceType::Global);
    }

    // The memory space of a variable's array storage.
    static ASR::memory_spaceType var_memory_space(ASR::ttype_t *type) {
        ASR::ttype_t *base =
            ASRUtils::type_get_past_allocatable_pointer(type);
        if (ASR::is_a<ASR::Array_t>(*base)) {
            return ASR::down_cast<ASR::Array_t>(base)->m_memory_space;
        }
        return ASR::memory_spaceType::Global;
    }

    // C++ keywords and alternative operator tokens are reserved identifiers
    // in every shading language the backends target, all of which are C++
    // dialects. Fortran allows them as user-defined names, so we must rename
    // them when emitting device code.
    static std::string sanitize_name(const std::string &name) {
        if (is_cpp_keyword(name)) {
            return "_lfortran_" + name;
        }
        return name;
    }

    std::string get_indent() {
        return std::string(indent_level * 4, ' ');
    }

    // A type the emitter has no device type of the host's width for. The
    // launch declines these, so reaching one is a bug in that agreement;
    // emitting a comment makes the generated source fail to build instead of
    // building into wrong numbers.
    std::string unsupported_gpu_type(const std::string &name, int kind) {
        return "/* unsupported " + name + "(" + std::to_string(kind) +
            ") on the gpu */";
    }

    // C and MSL promote integer(1)/(2) operands of arithmetic to int, so
    // such an expression has to spell its own device type to keep the
    // Fortran kind ASR gives it (overloaded calls such as min need it).
    static bool is_narrow_integer(ASR::ttype_t *type) {
        return ASRUtils::is_integer(*type) &&
            ASRUtils::extract_kind_from_ttype_t(type) < 4;
    }

    // min/max of any number of arguments (folded from the left), each
    // spelled with the result's device type when that is narrower than int.
    void emit_min_max(const char *name, ASR::ttype_t *type,
            const std::vector<ASR::expr_t*> &args) {
        std::string open = "", close = "";
        if (type && is_narrow_integer(type)) {
            open = "((" + gpu_type(type) + ")(";
            close = "))";
        }
        if (args.empty()) return;
        for (size_t i = 1; i < args.size(); i++) src << name << "(";
        src << open;
        if (args[0]) visit_expr(args[0]);
        src << close;
        for (size_t i = 1; i < args.size(); i++) {
            src << ", " << open;
            if (args[i]) visit_expr(args[i]);
            src << close << ")";
        }
    }

    // The unsigned integer type of the same width as gpu_type(type), for an
    // integer type.
    std::string unsigned_gpu_type(ASR::ttype_t *type) {
        int kind = checked_integer_cast<int>(
            ASR::down_cast<ASR::Integer_t>(type)->m_kind);
        if (kind == 1) return "uint8_t";
        if (kind == 2) return "uint16_t";
        if (kind == 4) return "unsigned int";
        if (kind == 8) return "unsigned long";
        return unsupported_gpu_type("integer", kind);
    }

    // The text around an extent or bound of an array that gives it the
    // integer type `type` of the size, lbound or ubound asking for it. The
    // value is rendered from what describes the array -- the int extents a
    // device routine is handed with 32-bit offsets, a literal lower bound
    // of 1, the declared dimensions -- in their own kind, so a kind wider
    // than int has to be spelled, or an overloaded call such as
    // max(1_8, size(v, kind=8)) sees an int beside a long.
    std::pair<std::string, std::string> widened_extent_parts(
            ASR::ttype_t *type) {
        if (ASRUtils::is_integer(*type) &&
                ASRUtils::extract_kind_from_ttype_t(type) > 4) {
            return {"((" + gpu_type(type) + ")(", "))"};
        }
        return {"", ""};
    }

    std::string gpu_type(ASR::ttype_t *type) {
        switch (type->type) {
            case ASR::ttypeType::Integer: {
                int kind = checked_integer_cast<int>(ASR::down_cast<ASR::Integer_t>(type)->m_kind);
                if (kind == 1) return "int8_t";
                if (kind == 2) return "int16_t";
                if (kind == 4) return "int";
                if (kind == 8) return "long";
                // gpu_scalar_width_supported keeps the launch from handing
                // over a width with no device type, so this is unreachable.
                // Emit something that does not compile rather than a type of
                // the wrong width, which would be silently wrong numbers.
                return unsupported_gpu_type("integer", kind);
            }
            case ASR::ttypeType::Real: {
                int kind = checked_integer_cast<int>(ASR::down_cast<ASR::Real_t>(type)->m_kind);
                if (kind == 4 || kind == 8) return dialect.real_type(kind);
                return unsupported_gpu_type("real", kind);
            }
            case ASR::ttypeType::Logical: {
                // Use int to match LLVM's i32 representation for Logical(4)
                int kind = checked_integer_cast<int>(ASR::down_cast<ASR::Logical_t>(type)->m_kind);
                if (kind == 1) return "char";
                if (kind == 2) return "short";
                if (kind == 4) return "int";
                // No device language has a 64-bit boolean; such a loop is an
                // error rather than a reinterpretation of the host's 8-byte
                // elements as 4-byte ones.
                return unsupported_gpu_type("logical", kind);
            }
            case ASR::ttypeType::Array: {
                ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(type);
                return gpu_type(arr->m_type);
            }
            case ASR::ttypeType::Allocatable: {
                ASR::Allocatable_t *alloc = ASR::down_cast<ASR::Allocatable_t>(type);
                return gpu_type(alloc->m_type);
            }
            case ASR::ttypeType::Pointer: {
                // An ASSOCIATE name bound to a variable is a pointer to it,
                // and the kernel holds the pointee by value, so it is
                // declared as what it points at -- the same way an
                // allocatable is declared as what it allocates.
                ASR::Pointer_t *ptr = ASR::down_cast<ASR::Pointer_t>(type);
                return gpu_type(ptr->m_type);
            }
            case ASR::ttypeType::StructType: {
                return "/* unsupported struct type */";
            }
            default:
                // Complex and character reach the device as nothing at all;
                // `float` was a guess that compiled and computed rubbish.
                return "/* unsupported type on the gpu */";
        }
    }

    bool is_array_type(ASR::ttype_t *type) {
        if (type->type == ASR::ttypeType::Array) return true;
        if (type->type == ASR::ttypeType::Pointer) {
            ASR::ttype_t *inner = ASR::down_cast<ASR::Pointer_t>(type)->m_type;
            return inner->type == ASR::ttypeType::Array;
        }
        return false;
    }

    // Emit a local variable declaration, including array dimensions.
    // For scalars: `float x;`
    // For arrays:  `float x[3];` or `float x[n];` (VLA)
    // For allocatable arrays: `float x[N];` (fixed-size from Allocate)
    // A named constant is declared wherever it is scoped and initialised
    // from its value: nothing ever assigns to it, so a declaration without
    // the initialiser leaves every reference reading whatever the thread's
    // stack happened to hold.
    void emit_named_constant_decl(ASR::Variable_t *var) {
        // A derived-type constant device code cannot be given the value of,
        // an array of derived-type values or one with such a component, is
        // not declared: the kernel plan declines a loop whose device code
        // reads one, so only one nothing reads, whose declaration would be
        // left out anyway, gets here.
        if (ASR::is_a<ASR::StructType_t>(
                *ASRUtils::extract_type(var->m_type))) {
            if (ASRUtils::is_array(var->m_type)
                    || !ASR::is_a<ASR::StructConstant_t>(*var->m_value)) {
                return;
            }
            ASR::StructConstant_t *sc =
                ASR::down_cast<ASR::StructConstant_t>(var->m_value);
            ASR::symbol_t *st = ASRUtils::symbol_get_past_external(
                sc->m_dt_sym);
            size_t next_arg = 0;
            if (!ASR::is_a<ASR::Struct_t>(*st)
                    || !gpu_struct_constant_unsupported_component(
                        ASR::down_cast<ASR::Struct_t>(st), sc, next_arg)
                        .empty()) {
                return;
            }
        }
        if (ASR::is_a<ASR::Array_t>(*var->m_type)) {
            ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(var->m_type);
            int64_t total = 1;
            for (size_t d = 0; d < arr->n_dims; d++) {
                if (arr->m_dims[d].m_length &&
                        ASR::is_a<ASR::IntegerConstant_t>(
                            *arr->m_dims[d].m_length)) {
                    total *= ASR::down_cast<ASR::IntegerConstant_t>(
                        arr->m_dims[d].m_length)->m_n;
                }
            }
            src << get_indent() << "const " << gpu_type(arr->m_type)
                << " " << sanitize_name(std::string(var->m_name))
                << "[" << total << "] = {";
            if (ASR::is_a<ASR::ArrayConstant_t>(*var->m_value)) {
                ASR::ArrayConstant_t *ac =
                    ASR::down_cast<ASR::ArrayConstant_t>(var->m_value);
                for (int64_t i = 0; i < total; i++) {
                    if (i > 0) src << ", ";
                    src << ASRUtils::fetch_ArrayConstant_value(ac, i);
                }
            }
            src << "};\n";
        } else {
            src << get_indent() << "const "
                << (is_struct_type(var->m_type) ? get_struct_name(var)
                    : gpu_type(var->m_type))
                << " " << sanitize_name(std::string(var->m_name))
                << " = ";
            visit_expr(var->m_value);
            src << ";\n";
        }
    }

    // The brace initialiser of the device struct `st` from the values of a
    // derived-type constant, starting at its value `next_arg`: those of the
    // parent's components come first, as the parent member of the device
    // struct does. False for a component the device cannot be given a
    // value of this way.
    bool struct_constant_initializer(ASR::Struct_t *st,
            ASR::StructConstant_t *sc, size_t &next_arg, std::string &init) {
        std::string out = "{";
        bool first = true;
        if (st->m_parent) {
            ASR::symbol_t *parent = ASRUtils::symbol_get_past_external(
                st->m_parent);
            std::string parent_init;
            if (!ASR::is_a<ASR::Struct_t>(*parent)
                    || !struct_constant_initializer(
                        ASR::down_cast<ASR::Struct_t>(parent), sc, next_arg,
                        parent_init)) {
                return false;
            }
            out += parent_init;
            first = false;
        }
        for (size_t i = 0; i < st->n_members; i++) {
            ASR::symbol_t *mem = st->m_symtab->get_symbol(st->m_members[i]);
            if (!mem || !ASR::is_a<ASR::Variable_t>(*mem)) continue;
            ASR::Variable_t *mv = ASR::down_cast<ASR::Variable_t>(mem);
            if (next_arg >= sc->n_args) return false;
            ASR::expr_t *value = sc->m_args[next_arg++].m_value;
            if (!value || ASRUtils::is_allocatable_or_pointer(mv->m_type)) {
                return false;
            }
            if (!first) out += ", ";
            first = false;
            ASR::ttype_t *elem = ASRUtils::type_get_past_array(mv->m_type);
            if (is_struct_type(mv->m_type)) {
                if (is_array_type(mv->m_type) || !mv->m_type_declaration
                        || !ASR::is_a<ASR::StructConstant_t>(*value)) {
                    return false;
                }
                ASR::symbol_t *inner = ASRUtils::symbol_get_past_external(
                    mv->m_type_declaration);
                if (!ASR::is_a<ASR::Struct_t>(*inner)) return false;
                size_t inner_arg = 0;
                std::string inner_init;
                if (!struct_constant_initializer(
                        ASR::down_cast<ASR::Struct_t>(inner),
                        ASR::down_cast<ASR::StructConstant_t>(value),
                        inner_arg, inner_init)) {
                    return false;
                }
                out += inner_init;
            } else if (is_array_type(mv->m_type)) {
                if (!ASR::is_a<ASR::ArrayConstant_t>(*value)
                        || (!ASR::is_a<ASR::Integer_t>(*elem)
                            && !ASR::is_a<ASR::Real_t>(*elem))) {
                    return false;
                }
                ASR::ArrayConstant_t *ac =
                    ASR::down_cast<ASR::ArrayConstant_t>(value);
                int64_t total = get_total_elements(mv->m_type);
                out += "{";
                for (int64_t k = 0; k < total; k++) {
                    if (k > 0) out += ", ";
                    out += ASRUtils::fetch_ArrayConstant_value(ac, k);
                }
                out += "}";
            } else {
                out += expr_str(value);
            }
        }
        init = out + "}";
        return true;
    }

    void emit_local_var_decl(ASR::Variable_t *var) {
        ASR::ttype_t *type = var->m_type;
        if (var->m_storage == ASR::storage_typeType::Parameter
                && var->m_value) {
            emit_named_constant_decl(var);
            return;
        }
        ASR::ttype_t *base_type = ASRUtils::type_get_past_allocatable(type);
        bool is_alloc = ASRUtils::is_allocatable(type);
        // Pointer to array: emit as device or thread pointer depending
        // on whether it points to a device buffer or local array.
        if (ASR::is_a<ASR::Pointer_t>(*base_type)) {
            ASR::ttype_t *ptr_inner = ASR::down_cast<ASR::Pointer_t>(
                base_type)->m_type;
            if (ASR::is_a<ASR::Array_t>(*ptr_inner)) {
                ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(ptr_inner);
                std::string vname(var->m_name);
                std::string elem_type = is_struct_type(arr->m_type)
                    ? get_struct_name(var) : gpu_type(arr->m_type);
                if (ptr_to_local_alloc.count((ASR::symbol_t*)var)) {
                    src << get_indent()
                        << space_prefix(ASR::memory_spaceType::Thread)
                        << elem_type
                        << "* " << sanitize_name(vname) << ";\n";
                } else {
                    std::string ptr_addr =
                        space_prefix(arr->m_memory_space);
                    src << get_indent() << ptr_addr
                        << elem_type
                        << "* " << sanitize_name(vname) << ";\n";
                }
                return;
            }
        }
        if (ASR::is_a<ASR::Array_t>(*base_type)) {
            ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(base_type);
            std::string elem_type;
            if (is_struct_type(arr->m_type)) {
                elem_type = get_struct_name(var);
            } else {
                elem_type = gpu_type(arr->m_type);
            }
            {
                // An array the device cannot size on entry is backed by a
                // per-thread slice of a workspace buffer the host allocated.
                std::string vname(var->m_name);
                auto vla_it = std::find_if(
                    current_vla_infos.begin(), current_vla_infos.end(),
                    [&](const GpuVlaWorkspace &ws) {
                        return ws.var == &var->base;
                    });
                if (vla_it != current_vla_infos.end()) {
                    std::string extent = workspace_extent_str(*vla_it);
                    src << get_indent() << global_prefix() << elem_type
                        << "* " << vname << " = "
                        << workspace_pointer_str(*vla_it) << ";\n";
                    local_alloc_arrays.insert(&var->base);
                    int64_t total_const_size = 1;
                    bool all_const = true;
                    for (const GpuVlaDim &dim : vla_it->dims) {
                        if (!dim.is_constant) { all_const = false; break; }
                        total_const_size *= dim.constant_value;
                    }
                    if (all_const) {
                        alloc_array_sizes[vname] = total_const_size;
                    } else {
                        alloc_array_size_exprs[vname] = extent;
                    }
                    return;
                }
            }
            // An array of the iteration that the lanes of a block share
            // (gpu_vector_lanes.cpp) is the block's.
            std::string space = arr->m_memory_space
                    == ASR::memory_spaceType::Shared
                ? space_prefix(arr->m_memory_space) : std::string();
            src << get_indent() << space << elem_type << " "
                << sanitize_name(std::string(var->m_name));
            if (is_alloc) {
                // Use pre-scanned compile-time size, runtime
                // expression, or fallback
                std::string vname(var->m_name);
                auto it = alloc_array_sizes.find(vname);
                if (it != alloc_array_sizes.end()) {
                    src << "[" << it->second << "]";
                } else {
                    auto eit = alloc_array_size_exprs.find(vname);
                    if (eit != alloc_array_size_exprs.end()) {
                        src << "[" << eit->second << "]";
                    } else {
                        throw CodeGenError(
                            "gpu offload: local array '" + vname +
                            "' has no host-measurable extent");
                    }
                }
                local_alloc_arrays.insert(&var->base);
            } else if (arr->n_dims > 1) {
                // Multi-dimensional arrays are flattened to 1D because
                // ArrayItem uses linearized column-major indexing
                int64_t total = get_total_elements(base_type);
                src << "[" << total << "]";
            } else {
                src << "[";
                if (arr->m_dims[0].m_length) {
                    visit_expr(arr->m_dims[0].m_length);
                }
                src << "]";
            }
            src << ";\n";
        } else if (is_struct_type(base_type)) {
            src << get_indent() << get_struct_name(var) << " "
                << sanitize_name(std::string(var->m_name)) << ";\n";
        } else {
            src << get_indent() << gpu_type(type) << " "
                << sanitize_name(std::string(var->m_name)) << ";\n";
        }
    }

    // Get total number of elements for a multi-dimensional array
    int64_t get_total_elements(ASR::ttype_t *type) {
        if (type->type != ASR::ttypeType::Array) return 1;
        ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(type);
        int64_t total = 1;
        for (size_t i = 0; i < arr->n_dims; i++) {
            if (arr->m_dims[i].m_length &&
                ASR::is_a<ASR::IntegerConstant_t>(*arr->m_dims[i].m_length)) {
                total *= ASR::down_cast<ASR::IntegerConstant_t>(
                    arr->m_dims[i].m_length)->m_n;
            }
        }
        return total;
    }

    // Compute the total allocation size from an Allocate statement's
    // alloc_arg dimensions. Returns -1 if any dimension is non-constant.
    int64_t compute_alloc_size(ASR::alloc_arg_t &arg) {
        int64_t total = 1;
        for (size_t d = 0; d < arg.n_dims; d++) {
            ASR::dimension_t &dim = arg.m_dims[d];
            if (!dim.m_length) return -1;
            if (!ASR::is_a<ASR::IntegerConstant_t>(*dim.m_length))
                return -1;
            total *= ASR::down_cast<ASR::IntegerConstant_t>(
                dim.m_length)->m_n;
        }
        return total;
    }

    // The element count an `allocate` gives an array, as the shader spells
    // it, used when compile-time constant evaluation fails. The string is
    // pasted into declarations the scope emits on entry, ahead of the
    // statements that give the scope's own names their values, so a name
    // the kernel body binds stands for the value it is bound to, never for
    // the variable, which is not written yet at that point.
    std::string compute_alloc_size_expr(ASR::alloc_arg_t &arg) {
        std::stringstream save;
        save << src.str();
        std::string result;
        bool first = true;
        for (size_t d = 0; d < arg.n_dims; d++) {
            ASR::dimension_t &dim = arg.m_dims[d];
            if (!dim.m_length) return "";
            src.str("");
            emit_workspace_extent(dim.m_length);
            std::string dim_expr = src.str();
            if (dim_expr.empty()) return "";
            if (!first) result += " * ";
            first = false;
            result += "(" + dim_expr + ")";
        }
        src.str("");
        src << save.str();
        return result;
    }

    // Recursively scan a statement list for Allocate and Associate
    // statements, recursing into nested control flow.
    void scan_stmts_recursive(ASR::stmt_t **stmts, size_t n,
            const std::map<std::string,
                std::map<size_t, int64_t>> &func_allocs,
            const std::map<std::string,
                std::map<size_t, size_t>> &func_param_copies,
            const std::map<std::string,
                std::map<size_t, std::pair<size_t, std::string>>>
                &func_struct_deps = {},
            const std::map<std::string, std::string>
                &struct_origin_array = {}) {
        for (size_t i = 0; i < n; i++) {
            scan_stmt_for_alloc_sizes(stmts[i], func_allocs,
                func_param_copies, func_struct_deps,
                struct_origin_array);
            // Recurse into nested control flow
            switch (stmts[i]->type) {
                case ASR::stmtType::WhileLoop: {
                    ASR::WhileLoop_t *wl =
                        ASR::down_cast<ASR::WhileLoop_t>(stmts[i]);
                    scan_stmts_recursive(wl->m_body, wl->n_body,
                        func_allocs, func_param_copies,
                        func_struct_deps, struct_origin_array);
                    break;
                }
                case ASR::stmtType::DoLoop: {
                    ASR::DoLoop_t *dl =
                        ASR::down_cast<ASR::DoLoop_t>(stmts[i]);
                    scan_stmts_recursive(dl->m_body, dl->n_body,
                        func_allocs, func_param_copies,
                        func_struct_deps, struct_origin_array);
                    break;
                }
                case ASR::stmtType::DoConcurrentLoop: {
                    ASR::DoConcurrentLoop_t *dc =
                        ASR::down_cast<ASR::DoConcurrentLoop_t>(stmts[i]);
                    scan_stmts_recursive(dc->m_body, dc->n_body,
                        func_allocs, func_param_copies,
                        func_struct_deps, struct_origin_array);
                    break;
                }
                case ASR::stmtType::If: {
                    ASR::If_t *if_s =
                        ASR::down_cast<ASR::If_t>(stmts[i]);
                    scan_stmts_recursive(if_s->m_body, if_s->n_body,
                        func_allocs, func_param_copies,
                        func_struct_deps, struct_origin_array);
                    scan_stmts_recursive(if_s->m_orelse, if_s->n_orelse,
                        func_allocs, func_param_copies,
                        func_struct_deps, struct_origin_array);
                    break;
                }
                case ASR::stmtType::AssociateBlockCall: {
                    ASR::AssociateBlock_t *ab =
                        ASR::down_cast<ASR::AssociateBlock_t>(
                            ASR::down_cast<ASR::AssociateBlockCall_t>(
                                stmts[i])->m_m);
                    GpuEmissionScope emission_scope(active_scope, ab->m_symtab);
                    scan_stmts_recursive(ab->m_body, ab->n_body,
                        func_allocs, func_param_copies,
                        func_struct_deps, struct_origin_array);
                    break;
                }
                case ASR::stmtType::BlockCall: {
                    ASR::Block_t *block =
                        ASR::down_cast<ASR::Block_t>(
                            ASR::down_cast<ASR::BlockCall_t>(
                                stmts[i])->m_m);
                    GpuEmissionScope emission_scope(active_scope, block->m_symtab);
                    scan_stmts_recursive(block->m_body, block->n_body,
                        func_allocs, func_param_copies,
                        func_struct_deps, struct_origin_array);
                    break;
                }
                default:
                    break;
            }
        }
    }

    // Recursively scan statements for assignment-based size propagation.
    void propagate_stmts_recursive(ASR::stmt_t **stmts, size_t n,
            bool &changed) {
        for (size_t i = 0; i < n; i++) {
            changed |= propagate_alloc_size_from_stmt(stmts[i]);
            switch (stmts[i]->type) {
                case ASR::stmtType::WhileLoop: {
                    ASR::WhileLoop_t *wl =
                        ASR::down_cast<ASR::WhileLoop_t>(stmts[i]);
                    propagate_stmts_recursive(wl->m_body, wl->n_body,
                        changed);
                    break;
                }
                case ASR::stmtType::DoLoop: {
                    ASR::DoLoop_t *dl =
                        ASR::down_cast<ASR::DoLoop_t>(stmts[i]);
                    propagate_stmts_recursive(dl->m_body, dl->n_body,
                        changed);
                    break;
                }
                case ASR::stmtType::DoConcurrentLoop: {
                    ASR::DoConcurrentLoop_t *dc =
                        ASR::down_cast<ASR::DoConcurrentLoop_t>(stmts[i]);
                    propagate_stmts_recursive(dc->m_body, dc->n_body,
                        changed);
                    break;
                }
                case ASR::stmtType::If: {
                    ASR::If_t *if_s =
                        ASR::down_cast<ASR::If_t>(stmts[i]);
                    propagate_stmts_recursive(if_s->m_body, if_s->n_body,
                        changed);
                    propagate_stmts_recursive(if_s->m_orelse,
                        if_s->n_orelse, changed);
                    break;
                }
                case ASR::stmtType::AssociateBlockCall: {
                    ASR::AssociateBlock_t *ab =
                        ASR::down_cast<ASR::AssociateBlock_t>(
                            ASR::down_cast<ASR::AssociateBlockCall_t>(
                                stmts[i])->m_m);
                    GpuEmissionScope emission_scope(active_scope, ab->m_symtab);
                    propagate_stmts_recursive(ab->m_body, ab->n_body,
                        changed);
                    break;
                }
                case ASR::stmtType::BlockCall: {
                    ASR::Block_t *block =
                        ASR::down_cast<ASR::Block_t>(
                            ASR::down_cast<ASR::BlockCall_t>(
                                stmts[i])->m_m);
                    GpuEmissionScope emission_scope(active_scope, block->m_symtab);
                    propagate_stmts_recursive(block->m_body,
                        block->n_body, changed);
                    break;
                }
                default:
                    break;
            }
        }
    }

    // Pre-scan functions defined in the kernel scope to collect
    // allocation sizes. For each function, records which parameter
    // index is allocated and its compile-time size. Then scans
    // kernel body SubroutineCalls to map caller local variables
    // to those sizes, and propagates through assignments.
    void prescan_alloc_sizes(const ASR::Function_t &kf) {
        GpuEmissionScope emission_scope(active_scope, kf.m_symtab);
        alloc_array_sizes.clear();
        alloc_array_size_exprs.clear();
        array_size_source_expr.clear();
        ptr_to_local_alloc.clear();
        kernel_arg_vars.clear();
        vla_workspace_vars.clear();
        prescan_local_allocs.clear();
        // Collect kernel argument names (device buffer parameters)
        for (size_t i = 0; i < kf.n_args; i++) {
            ASR::Var_t *v = ASR::down_cast<ASR::Var_t>(kf.m_args[i]);
            kernel_arg_vars.insert(
                ASRUtils::symbol_get_past_external(v->m_v));
        }
        // Collect VLA workspace variable names (allocatable arrays
        // with non-constant dimensions in Block scopes). These are
        // backed by device buffers and must keep device address space.
        for (size_t bi = 0; bi < kf.n_body; bi++) {
            if (kf.m_body[bi]->type != ASR::stmtType::BlockCall) continue;
            ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(
                ASR::down_cast<ASR::BlockCall_t>(kf.m_body[bi])->m_m);
            GpuEmissionScope emission_scope(active_scope, block->m_symtab);
            for (auto &item : block->m_symtab->get_scope()) {
                if (!ASR::is_a<ASR::Variable_t>(*item.second)) continue;
                ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(
                    item.second);
                ASR::ttype_t *vtype = var->m_type;
                if (!ASR::is_a<ASR::Array_t>(*vtype)) continue;
                ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(vtype);
                for (size_t d = 0; d < arr->n_dims; d++) {
                    if (arr->m_dims[d].m_length &&
                            !ASR::is_a<ASR::IntegerConstant_t>(
                                *arr->m_dims[d].m_length)) {
                        vla_workspace_vars.insert(item.second);
                        break;
                    }
                }
            }
        }
        // Also include kernel-scope VLA workspaces (from
        // current_vla_infos, which covers allocatable arrays with
        // runtime Allocate dimensions). These get device buffers.
        for (const auto &ws : current_vla_infos) {
            if (ws.var) vla_workspace_vars.insert(ws.var);
        }
        // Step 1: For each function in kernel scope, find Allocate
        // stmts and record param_index → size. Also detect assignments
        // of FixedSizeArray locals to output parameters (the passes may
        // lower allocatable array constants into a local FixedSizeArray
        // assigned to the out parameter, removing the Allocate).
        // Also detect out_param = in_param assignments (the out param
        // inherits the same size as the in param at the call site).
        std::map<std::string, std::map<size_t, int64_t>> func_allocs;
        std::map<std::string, std::map<size_t, size_t>> func_param_copies;
        // Maps fn_name -> {out_param_idx -> (in_param_idx, member_name)}
        // for assignments like out_param = in_param%member where member
        // is an allocatable array. Used to resolve dynamic sizes at call sites.
        std::map<std::string,
            std::map<size_t, std::pair<size_t, std::string>>>
            func_struct_member_deps;
        for (auto &item : kf.m_symtab->get_scope()) {
            if (!ASR::is_a<ASR::Function_t>(*item.second)) continue;
            ASR::Function_t *fn = ASR::down_cast<ASR::Function_t>(
                item.second);
            std::string fn_name(fn->m_name);
            // Which dummy each parameter of the routine is. A statement
            // that names one is answered from here, so nothing below has
            // to walk the argument list a second time comparing spellings
            // -- and a local that happens to share a dummy's name is no
            // longer mistaken for the dummy.
            std::map<ASR::symbol_t*, size_t> param_index;
            for (size_t pi = 0; pi < fn->n_args; pi++) {
                param_index[ASR::down_cast<ASR::Var_t>(
                    fn->m_args[pi])->m_v] = pi;
            }
            // The local FixedSizeArray variables, and how many elements
            // each holds.
            std::map<ASR::symbol_t*, int64_t> local_fixed_sizes;
            for (auto &sym : fn->m_symtab->get_scope()) {
                if (!ASR::is_a<ASR::Variable_t>(*sym.second)) continue;
                ASR::Variable_t *var =
                    ASR::down_cast<ASR::Variable_t>(sym.second);
                ASR::ttype_t *vtype = var->m_type;
                if (!ASR::is_a<ASR::Array_t>(*vtype)) continue;
                ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(vtype);
                if (arr->m_physical_type !=
                        ASR::array_physical_typeType::FixedSizeArray)
                    continue;
                int64_t total = 1;
                bool all_const = true;
                for (size_t d = 0; d < arr->n_dims; d++) {
                    if (arr->m_dims[d].m_length &&
                            ASR::is_a<ASR::IntegerConstant_t>(
                                *arr->m_dims[d].m_length)) {
                        total *= ASR::down_cast<ASR::IntegerConstant_t>(
                            arr->m_dims[d].m_length)->m_n;
                    } else {
                        all_const = false;
                        break;
                    }
                }
                if (all_const && total > 0) {
                    local_fixed_sizes[sym.second] = total;
                }
            }
            for (size_t si = 0; si < fn->n_body; si++) {
                if (fn->m_body[si]->type == ASR::stmtType::Allocate) {
                    ASR::Allocate_t *alloc =
                        ASR::down_cast<ASR::Allocate_t>(fn->m_body[si]);
                    for (size_t ai = 0; ai < alloc->n_args; ai++) {
                        if (!alloc->m_args[ai].m_a) continue;
                        if (!ASR::is_a<ASR::Var_t>(
                                *alloc->m_args[ai].m_a))
                            continue;
                        ASR::symbol_t *alloc_var =
                            ASR::down_cast<ASR::Var_t>(
                                alloc->m_args[ai].m_a)->m_v;
                        int64_t sz = compute_alloc_size(
                            alloc->m_args[ai]);
                        if (sz <= 0) continue;
                        auto pit = param_index.find(alloc_var);
                        if (pit != param_index.end()) {
                            func_allocs[fn_name][pit->second] = sz;
                        }
                    }
                } else if (fn->m_body[si]->type ==
                        ASR::stmtType::Assignment) {
                    ASR::Assignment_t *asgn =
                        ASR::down_cast<ASR::Assignment_t>(
                            fn->m_body[si]);
                    if (!ASR::is_a<ASR::Var_t>(*asgn->m_target)) continue;
                    auto tgt_it = param_index.find(
                        ASR::down_cast<ASR::Var_t>(asgn->m_target)->m_v);
                    if (tgt_it == param_index.end()) continue;
                    size_t tgt_idx = tgt_it->second;
                    if (ASR::is_a<ASR::Var_t>(*asgn->m_value)) {
                        ASR::symbol_t *val = ASR::down_cast<ASR::Var_t>(
                            asgn->m_value)->m_v;
                        auto fit = local_fixed_sizes.find(val);
                        if (fit != local_fixed_sizes.end()) {
                            if (!func_allocs[fn_name].count(tgt_idx)) {
                                func_allocs[fn_name][tgt_idx] =
                                    fit->second;
                            }
                        } else {
                            auto vit = param_index.find(val);
                            if (vit != param_index.end()) {
                                func_param_copies[fn_name][tgt_idx] =
                                    vit->second;
                            }
                        }
                    } else if (ASR::is_a<ASR::StructInstanceMember_t>(
                                *asgn->m_value)) {
                        // out_param = in_param%member: the out param
                        // inherits the size of the struct member.
                        ASR::StructInstanceMember_t *sm =
                            ASR::down_cast<ASR::StructInstanceMember_t>(
                                asgn->m_value);
                        if (ASR::is_a<ASR::Var_t>(*sm->m_v)) {
                            auto sit = param_index.find(
                                ASR::down_cast<ASR::Var_t>(
                                    sm->m_v)->m_v);
                            if (sit != param_index.end()) {
                                std::string mem_name =
                                    ASRUtils::symbol_name(
                                        ASRUtils::symbol_get_past_external(
                                            sm->m_m));
                                func_struct_member_deps[fn_name]
                                    [tgt_idx] = {sit->second, mem_name};
                            }
                        }
                    }
                }
            }
        }
        // Step 2: Identify local allocatable arrays that will be
        // emitted as fixed-size thread-local arrays. Any allocatable
        // Array variable in the kernel (or its blocks) that is not a
        // kernel argument and not a VLA workspace is thread-local.
        // This must happen BEFORE scanning statements so that
        // Associate handlers can correctly tag pointer variables
        // pointing to local allocatables as thread-space.
        auto mark_local_allocs = [&](SymbolTable *symtab) {
            for (auto &item : symtab->get_scope()) {
                if (!ASR::is_a<ASR::Variable_t>(*item.second))
                    continue;
                ASR::Variable_t *var =
                    ASR::down_cast<ASR::Variable_t>(item.second);
                if (!ASRUtils::is_allocatable(var->m_type)) continue;
                ASR::ttype_t *inner =
                    ASRUtils::type_get_past_allocatable(var->m_type);
                if (!ASR::is_a<ASR::Array_t>(*inner)) continue;
                if (kernel_arg_vars.count(item.second)) continue;
                if (vla_workspace_vars.count(item.second)) continue;
                prescan_local_allocs.insert(item.second);
            }
        };
        mark_local_allocs(kf.m_symtab);
        for (size_t bi = 0; bi < kf.n_body; bi++) {
            if (kf.m_body[bi]->type == ASR::stmtType::BlockCall) {
                ASR::Block_t *block =
                    ASR::down_cast<ASR::Block_t>(
                        ASR::down_cast<ASR::BlockCall_t>(
                            kf.m_body[bi])->m_m);
                GpuEmissionScope emission_scope(active_scope, block->m_symtab);
                mark_local_allocs(block->m_symtab);
            } else if (kf.m_body[bi]->type ==
                    ASR::stmtType::AssociateBlockCall) {
                ASR::AssociateBlock_t *ab =
                    ASR::down_cast<ASR::AssociateBlock_t>(
                        ASR::down_cast<ASR::AssociateBlockCall_t>(
                            kf.m_body[bi])->m_m);
                GpuEmissionScope emission_scope(active_scope, ab->m_symtab);
                mark_local_allocs(ab->m_symtab);
            }
        }
        // Step 2b: Build struct origin map. When a local struct temp
        // is assigned from an ArrayItem (e.g., temp = arr(i)), record
        // the source array name so we can resolve member sizes later.
        std::map<std::string, std::string> struct_origin_array;
        std::function<void(ASR::stmt_t**, size_t)>
            scan_struct_origins =
            [&](ASR::stmt_t **stmts, size_t n) {
            for (size_t si = 0; si < n; si++) {
                ASR::stmt_t *s = stmts[si];
                if (s->type == ASR::stmtType::Assignment) {
                    ASR::Assignment_t *asgn =
                        ASR::down_cast<ASR::Assignment_t>(s);
                    if (!ASR::is_a<ASR::Var_t>(*asgn->m_target))
                        continue;
                    std::string tgt = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(
                            asgn->m_target)->m_v);
                    if (ASR::is_a<ASR::ArrayItem_t>(
                            *asgn->m_value)) {
                        ASR::ArrayItem_t *ai =
                            ASR::down_cast<ASR::ArrayItem_t>(
                                asgn->m_value);
                        if (ASR::is_a<ASR::Var_t>(*ai->m_v)) {
                            std::string arr_name =
                                ASRUtils::symbol_name(
                                    ASR::down_cast<ASR::Var_t>(
                                        ai->m_v)->m_v);
                            struct_origin_array[tgt] = arr_name;
                        }
                    }
                } else if (s->type == ASR::stmtType::WhileLoop) {
                    ASR::WhileLoop_t *wl =
                        ASR::down_cast<ASR::WhileLoop_t>(s);
                    scan_struct_origins(wl->m_body, wl->n_body);
                } else if (s->type == ASR::stmtType::DoLoop) {
                    ASR::DoLoop_t *dl =
                        ASR::down_cast<ASR::DoLoop_t>(s);
                    scan_struct_origins(dl->m_body, dl->n_body);
                } else if (s->type == ASR::stmtType::DoConcurrentLoop) {
                    ASR::DoConcurrentLoop_t *dc =
                        ASR::down_cast<ASR::DoConcurrentLoop_t>(s);
                    scan_struct_origins(dc->m_body, dc->n_body);
                } else if (s->type == ASR::stmtType::If) {
                    ASR::If_t *ifs =
                        ASR::down_cast<ASR::If_t>(s);
                    scan_struct_origins(ifs->m_body, ifs->n_body);
                    scan_struct_origins(
                        ifs->m_orelse, ifs->n_orelse);
                }
            }
        };
        scan_struct_origins(kf.m_body, kf.n_body);
        for (size_t bi = 0; bi < kf.n_body; bi++) {
            if (kf.m_body[bi]->type == ASR::stmtType::BlockCall) {
                ASR::Block_t *block =
                    ASR::down_cast<ASR::Block_t>(
                        ASR::down_cast<ASR::BlockCall_t>(
                            kf.m_body[bi])->m_m);
                GpuEmissionScope emission_scope(active_scope, block->m_symtab);
                scan_struct_origins(block->m_body,
                    block->n_body);
            }
        }
        // Step 3: Recursively scan all kernel body statements
        // (including inside WhileLoops, DoLoops, If blocks)
        scan_stmts_recursive(kf.m_body, kf.n_body, func_allocs,
            func_param_copies, func_struct_member_deps,
            struct_origin_array);
        // Step 4: Scan blocks in kernel body for the same
        for (size_t bi = 0; bi < kf.n_body; bi++) {
            if (kf.m_body[bi]->type == ASR::stmtType::BlockCall) {
                ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(
                    ASR::down_cast<ASR::BlockCall_t>(
                        kf.m_body[bi])->m_m);
                GpuEmissionScope emission_scope(active_scope, block->m_symtab);
                scan_stmts_recursive(block->m_body, block->n_body,
                    func_allocs, func_param_copies,
                    func_struct_member_deps, struct_origin_array);
            } else if (kf.m_body[bi]->type ==
                    ASR::stmtType::AssociateBlockCall) {
                ASR::AssociateBlock_t *ab =
                    ASR::down_cast<ASR::AssociateBlock_t>(
                        ASR::down_cast<ASR::AssociateBlockCall_t>(
                            kf.m_body[bi])->m_m);
                GpuEmissionScope emission_scope(active_scope, ab->m_symtab);
                scan_stmts_recursive(ab->m_body, ab->n_body,
                    func_allocs, func_param_copies,
                    func_struct_member_deps, struct_origin_array);
            }
        }
        // Step 5: Propagate sizes through assignments
        // (if a = b and b has known size, a gets same size)
        bool changed = true;
        while (changed) {
            changed = false;
            propagate_stmts_recursive(kf.m_body, kf.n_body, changed);
            for (size_t bi = 0; bi < kf.n_body; bi++) {
                if (kf.m_body[bi]->type == ASR::stmtType::BlockCall) {
                    ASR::Block_t *block =
                        ASR::down_cast<ASR::Block_t>(
                            ASR::down_cast<ASR::BlockCall_t>(
                                kf.m_body[bi])->m_m);
                    GpuEmissionScope emission_scope(active_scope, block->m_symtab);
                    propagate_stmts_recursive(block->m_body,
                        block->n_body, changed);
                } else if (kf.m_body[bi]->type ==
                        ASR::stmtType::AssociateBlockCall) {
                    ASR::AssociateBlock_t *ab =
                        ASR::down_cast<ASR::AssociateBlock_t>(
                            ASR::down_cast<ASR::AssociateBlockCall_t>(
                                kf.m_body[bi])->m_m);
                    GpuEmissionScope emission_scope(active_scope, ab->m_symtab);
                    propagate_stmts_recursive(ab->m_body,
                        ab->n_body, changed);
                }
            }
        }
    }

    void scan_stmt_for_alloc_sizes(ASR::stmt_t *stmt,
            const std::map<std::string,
                std::map<size_t, int64_t>> &func_allocs,
            const std::map<std::string,
                std::map<size_t, size_t>> &func_param_copies,
            const std::map<std::string,
                std::map<size_t, std::pair<size_t, std::string>>>
                &func_struct_deps = {},
            const std::map<std::string, std::string>
                &struct_origin_array = {}) {
        if (stmt->type == ASR::stmtType::SubroutineCall) {
            ASR::SubroutineCall_t *sc =
                ASR::down_cast<ASR::SubroutineCall_t>(stmt);
            std::string fn_name(ASRUtils::symbol_name(
                ASRUtils::symbol_get_past_external(sc->m_name)));
            auto it = func_allocs.find(fn_name);
            if (it != func_allocs.end()) {
                for (auto &[param_idx, sz] : it->second) {
                    if (param_idx >= sc->n_args) continue;
                    ASR::expr_t *actual = sc->m_args[param_idx].m_value;
                    if (!actual || !ASR::is_a<ASR::Var_t>(*actual)) continue;
                    std::string actual_name = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(actual)->m_v);
                    alloc_array_sizes[actual_name] = sz;
                }
            }
            // out_param = in_param: propagate size from actual in arg
            // to actual out arg.
            auto cit = func_param_copies.find(fn_name);
            if (cit != func_param_copies.end()) {
                for (auto &[out_idx, in_idx] : cit->second) {
                    if (out_idx >= sc->n_args || in_idx >= sc->n_args)
                        continue;
                    ASR::expr_t *out_actual =
                        sc->m_args[out_idx].m_value;
                    ASR::expr_t *in_actual =
                        sc->m_args[in_idx].m_value;
                    if (!out_actual || !in_actual) continue;
                    if (!ASR::is_a<ASR::Var_t>(*out_actual)) continue;
                    std::string out_name = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(out_actual)->m_v);
                    if (alloc_array_sizes.count(out_name)) continue;
                    // Try to get size from the in actual arg's type
                    ASR::ttype_t *in_type =
                        ASRUtils::type_get_past_allocatable_pointer(
                            ASRUtils::expr_type(in_actual));
                    if (ASR::is_a<ASR::Array_t>(*in_type)) {
                        ASR::Array_t *arr =
                            ASR::down_cast<ASR::Array_t>(in_type);
                        int64_t total = 1;
                        bool all_const = true;
                        for (size_t d = 0; d < arr->n_dims; d++) {
                            if (arr->m_dims[d].m_length &&
                                    ASR::is_a<ASR::IntegerConstant_t>(
                                        *arr->m_dims[d].m_length)) {
                                total *=
                                    ASR::down_cast<
                                        ASR::IntegerConstant_t>(
                                            arr->m_dims[d].m_length)
                                        ->m_n;
                            } else {
                                all_const = false;
                                break;
                            }
                        }
                        if (all_const && total > 0) {
                            alloc_array_sizes[out_name] = total;
                        }
                    }
                    // Also propagate from in actual's alloc size
                    if (!alloc_array_sizes.count(out_name)
                            && ASR::is_a<ASR::Var_t>(*in_actual)) {
                        std::string in_name = ASRUtils::symbol_name(
                            ASR::down_cast<ASR::Var_t>(
                                in_actual)->m_v);
                        auto sit = alloc_array_sizes.find(in_name);
                        if (sit != alloc_array_sizes.end()) {
                            alloc_array_sizes[out_name] = sit->second;
                        } else {
                            auto eit =
                                alloc_array_size_exprs.find(in_name);
                            if (eit !=
                                    alloc_array_size_exprs.end()) {
                                alloc_array_size_exprs[out_name] =
                                    eit->second;
                            }
                        }
                    }
                }
            }
            // out_param = struct_param%member: resolve size from
            // the struct member's sizes buffer at the call site.
            auto mit = func_struct_deps.find(fn_name);
            if (mit != func_struct_deps.end()) {
                for (auto &[out_idx, dep] : mit->second) {
                    size_t struct_idx = dep.first;
                    std::string mem_name = dep.second;
                    if (out_idx >= sc->n_args ||
                            struct_idx >= sc->n_args) continue;
                    ASR::expr_t *out_actual =
                        sc->m_args[out_idx].m_value;
                    if (!out_actual ||
                        !ASR::is_a<ASR::Var_t>(*out_actual)) continue;
                    std::string out_name = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(out_actual)->m_v);
                    if (alloc_array_sizes.count(out_name) ||
                            alloc_array_size_exprs.count(out_name))
                        continue;
                    // Find the actual struct argument to get its
                    // array name for the sizes buffer lookup.
                    ASR::expr_t *struct_actual =
                        sc->m_args[struct_idx].m_value;
                    if (!struct_actual) continue;
                    // Check if struct arg is an ArrayItem (arr(i))
                    if (ASR::is_a<ASR::ArrayItem_t>(*struct_actual)) {
                        ASR::ArrayItem_t *ai =
                            ASR::down_cast<ASR::ArrayItem_t>(
                                struct_actual);
                        if (ASR::is_a<ASR::Var_t>(*ai->m_v)) {
                            std::string arr_name =
                                ASRUtils::symbol_name(
                                    ASR::down_cast<ASR::Var_t>(
                                        ai->m_v)->m_v);
                            std::string sizes_key =
                                GpuNames::member_sizes(arr_name,
                                    mem_name);
                            alloc_array_size_exprs[out_name] =
                                sizes_key + "[0]";
                        }
                    } else if (ASR::is_a<ASR::Var_t>(*struct_actual)) {
                        std::string sname = ASRUtils::symbol_name(
                            ASR::down_cast<ASR::Var_t>(
                                struct_actual)->m_v);
                        // If this struct was copied from an array
                        // element (e.g., temp = arr(i)), use the
                        // source array's sizes buffer.
                        auto oit = struct_origin_array.find(sname);
                        if (oit != struct_origin_array.end()) {
                            std::string sizes_key =
                                GpuNames::member_sizes(oit->second,
                                    mem_name);
                            alloc_array_size_exprs[out_name] =
                                sizes_key + "[0]";
                        } else {
                            std::string size_key =
                                GpuNames::member_size(sname, mem_name);
                            alloc_array_size_exprs[out_name] =
                                size_key;
                        }
                    }
                }
            }
        } else if (stmt->type == ASR::stmtType::Allocate) {
            ASR::Allocate_t *alloc =
                ASR::down_cast<ASR::Allocate_t>(stmt);
            for (size_t ai = 0; ai < alloc->n_args; ai++) {
                if (!alloc->m_args[ai].m_a) continue;
                if (!ASR::is_a<ASR::Var_t>(*alloc->m_args[ai].m_a))
                    continue;
                std::string vname = ASRUtils::symbol_name(
                    ASR::down_cast<ASR::Var_t>(
                        alloc->m_args[ai].m_a)->m_v);
                int64_t sz = compute_alloc_size(alloc->m_args[ai]);
                if (sz > 0) {
                    alloc_array_sizes[vname] = sz;
                } else {
                    std::string expr =
                        compute_alloc_size_expr(alloc->m_args[ai]);
                    if (!expr.empty()) {
                        alloc_array_size_exprs[vname] = expr;
                    }
                }
            }
        } else if (stmt->type == ASR::stmtType::Associate) {
            ASR::Associate_t *assoc =
                ASR::down_cast<ASR::Associate_t>(stmt);
            if (ASR::is_a<ASR::Var_t>(*assoc->m_target)) {
                ASR::symbol_t *tgt_sym =
                    ASRUtils::symbol_get_past_external(
                        ASR::down_cast<ASR::Var_t>(
                            assoc->m_target)->m_v);
                std::string tgt = ASRUtils::symbol_name(tgt_sym);
                // Case 1: Associate target = Var (direct variable)
                if (ASR::is_a<ASR::Var_t>(*assoc->m_value)) {
                    ASR::symbol_t *val_sym =
                        ASRUtils::symbol_get_past_external(
                            ASR::down_cast<ASR::Var_t>(
                                assoc->m_value)->m_v);
                    std::string val = ASRUtils::symbol_name(val_sym);
                    // Propagate alloc size info to the pointer target
                    if (local_alloc_arrays.count(val_sym) ||
                            alloc_array_sizes.count(val) ||
                            alloc_array_size_exprs.count(val)) {
                        auto sit = alloc_array_sizes.find(val);
                        if (sit != alloc_array_sizes.end()) {
                            alloc_array_size_exprs[tgt] =
                                std::to_string(sit->second);
                        } else {
                            auto eit =
                                alloc_array_size_exprs.find(val);
                            if (eit != alloc_array_size_exprs.end()) {
                                alloc_array_size_exprs[tgt] =
                                    eit->second;
                            }
                        }
                    }
                    // A non-allocatable, non-kernel-arg, non-VLA local
                    // array is in thread space (FixedSizeArray temps).
                    // Local allocatable arrays that were resolved to
                    // fixed-size thread-local arrays (in
                    // local_alloc_arrays) are also thread-space.
                    // VLA workspaces backed by device buffers stay
                    // device.
                    // A pointer bound to a pointer points where that
                    // one does.
                    if (ASR::is_a<ASR::Variable_t>(*val_sym) &&
                            ASRUtils::is_pointer(ASR::down_cast<
                                ASR::Variable_t>(val_sym)->m_type)) {
                        if (ptr_to_local_alloc.count(val_sym)) {
                            ptr_to_local_alloc.insert(tgt_sym);
                        }
                    } else if (!kernel_arg_vars.count(val_sym)) {
                        if (!vla_workspace_vars.count(val_sym) &&
                                (local_alloc_arrays.count(val_sym) ||
                                alloc_array_sizes.count(val) ||
                                alloc_array_size_exprs.count(val))) {
                            ptr_to_local_alloc.insert(tgt_sym);
                        } else {
                            if (ASR::is_a<ASR::Variable_t>(*val_sym)) {
                                ASR::ttype_t *vt =
                                    ASR::down_cast<ASR::Variable_t>(
                                        val_sym)->m_type;
                                if (prescan_local_allocs.count(val_sym)
                                        || (!ASRUtils::is_allocatable(vt)
                                        && !vla_workspace_vars.count(
                                            val_sym))) {
                                    ptr_to_local_alloc.insert(tgt_sym);
                                }
                            }
                        }
                    }
                }
                // Case 2: Associate target = ArraySection (pointer to
                // section of an array). Compute the section size so
                // that later Allocate statements referencing
                // ArraySize(target) can resolve correctly. Also track
                // whether the pointer is thread-space.
                if (ASR::is_a<ASR::ArraySection_t>(*assoc->m_value)) {
                    ASR::ArraySection_t *as =
                        ASR::down_cast<ASR::ArraySection_t>(
                            assoc->m_value);
                    std::string size_str = section_extent_str(
                        assoc->m_value, nullptr);
                    if (!size_str.empty()) {
                        alloc_array_size_exprs[tgt] = size_str;
                        array_size_source_expr[tgt] = assoc->m_value;
                    }
                    if (ASR::is_a<ASR::Var_t>(*as->m_v)) {
                        ASR::symbol_t *base_sym =
                            ASRUtils::symbol_get_past_external(
                                ASR::down_cast<ASR::Var_t>(
                                    as->m_v)->m_v);
                        std::string base = ASRUtils::symbol_name(base_sym);
                        if (!kernel_arg_vars.count(base_sym)) {
                            // Sections of pointer-to-local or
                            // local-alloc arrays are thread-space.
                            if (!vla_workspace_vars.count(base_sym) &&
                                    (ptr_to_local_alloc.count(base_sym) ||
                                    local_alloc_arrays.count(base_sym) ||
                                    alloc_array_sizes.count(base) ||
                                    alloc_array_size_exprs.count(
                                        base))) {
                                ptr_to_local_alloc.insert(tgt_sym);
                            } else {
                                if (ASR::is_a<ASR::Variable_t>(
                                        *base_sym)) {
                                    ASR::ttype_t *bt =
                                        ASR::down_cast<
                                            ASR::Variable_t>(
                                                base_sym)->m_type;
                                    if (prescan_local_allocs.count(
                                                base_sym) ||
                                            (!ASRUtils::is_allocatable(
                                                bt) &&
                                            !vla_workspace_vars
                                                .count(base_sym))) {
                                        ptr_to_local_alloc.insert(
                                            tgt_sym);
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }

    bool propagate_alloc_size_from_stmt(ASR::stmt_t *stmt) {
        if (stmt->type != ASR::stmtType::Assignment) return false;
        ASR::Assignment_t *a = ASR::down_cast<ASR::Assignment_t>(stmt);
        if (!ASR::is_a<ASR::Var_t>(*a->m_target)) return false;
        if (!ASR::is_a<ASR::Var_t>(*a->m_value)) return false;
        std::string tgt = ASRUtils::symbol_name(
            ASR::down_cast<ASR::Var_t>(a->m_target)->m_v);
        std::string val = ASRUtils::symbol_name(
            ASR::down_cast<ASR::Var_t>(a->m_value)->m_v);
        // Propagate compile-time sizes
        if (!alloc_array_sizes.count(tgt) && alloc_array_sizes.count(val)) {
            alloc_array_sizes[tgt] = alloc_array_sizes[val];
            return true;
        }
        // Propagate runtime size expressions
        if (!alloc_array_size_exprs.count(tgt)
                && alloc_array_size_exprs.count(val)) {
            alloc_array_size_exprs[tgt] = alloc_array_size_exprs[val];
            return true;
        }
        return false;
    }

    // Emit a pointer expression for an ArraySection. The result is a
    // device pointer to the first element of the section, suitable for
    // passing to a function that expects `device float*`.
    // For ArraySection(z, [1:2:1, i]) on a 2D (n1×n2) column-major
    // array, emits: z + linearized_index_of_section_start
    // Also records the section size in last_section_size for later use.
    void emit_array_section_pointer(ASR::expr_t *expr) {
        last_section_strides.clear();
        if (!ASR::is_a<ASR::ArraySection_t>(*expr)) {
            visit_expr(expr);
            return;
        }
        ASR::ArraySection_t *as = ASR::down_cast<ASR::ArraySection_t>(expr);
        std::string arr_name;
        if (ASR::is_a<ASR::Var_t>(*as->m_v)) {
            arr_name = ASRUtils::symbol_name(
                ASR::down_cast<ASR::Var_t>(as->m_v)->m_v);
        }
        ASR::ttype_t *arr_type = ASRUtils::type_get_past_allocatable_pointer(
            ASRUtils::expr_type(as->m_v));
        ASR::Array_t *arr = nullptr;
        if (ASR::is_a<ASR::Array_t>(*arr_type)) {
            arr = ASR::down_cast<ASR::Array_t>(arr_type);
        }
        // How far apart consecutive elements of each dimension of the base
        // are: what the base was registered with when it is itself a
        // strided view, the column-major products of its extents
        // otherwise. The extent is the one dim_extent_str() settles on,
        // the same one an ArrayItem is strided by: an array bound to a
        // workspace carries no extents in its own type and reads them off
        // the workspace the host sized the buffer from.
        std::vector<std::string> base_strides;
        if (!registered_strides(arr_name, as->n_args, base_strides)) {
            base_strides.clear();
            std::string stride = "1";
            for (size_t d = 0; d < as->n_args; d++) {
                base_strides.push_back(stride);
                if (arr && d + 1 < as->n_args && d < arr->n_dims) {
                    std::string len_str = dim_extent_str(arr, d, arr_name,
                        as->base.base.loc);
                    stride = stride == "1" ? len_str
                        : gpu_index_product(stride, len_str,
                            dialect.offset_kind());
                }
            }
        }
        // The section starts at the element its first subscripts select,
        // and steps through the base by the stride of each ranged
        // dimension times its step: a pointer to the first element and
        // these strides describe it, contiguous or not.
        std::stringstream size_ss;
        bool first_size = true;
        last_section_dim_sizes.clear();
        src << arr_name << " + ";
        bool first_dim = true;
        for (size_t d = 0; d < as->n_args; d++) {
            bool is_range = as->m_args[d].m_left && as->m_args[d].m_right
                && as->m_args[d].m_step;
            ASR::expr_t *idx_expr = is_range
                ? as->m_args[d].m_left
                : (as->m_args[d].m_right
                    ? as->m_args[d].m_right : as->m_args[d].m_left);
            const std::string &stride = base_strides[d];
            if (idx_expr) {
                if (!first_dim) src << " + ";
                first_dim = false;
                std::string lb = arr ? deferred_lower_bound_str(as->m_v,
                    arr, d) : std::string("1");
                if (stride != "1") src << "(" << stride << " * ";
                emit_offset_term(idx_expr, lb);
                if (stride != "1") src << ")";
            }
            if (is_range) {
                std::string dim_size = expr_str_of_range_extent(
                    &as->m_args[d]);
                if (!first_size) size_ss << " * ";
                first_size = false;
                size_ss << dim_size;
                last_section_dim_sizes.push_back(dim_size);
                if (section_step_is_one(as->m_args[d].m_step)) {
                    last_section_strides.push_back(stride);
                } else {
                    last_section_strides.push_back("(" + stride + " * ("
                        + expr_str(as->m_args[d].m_step) + "))");
                }
            }
        }
        if (first_dim) src << "0";
        if (!size_ss.str().empty()) {
            last_section_size = size_ss.str();
        }
    }

    // The extent of a ranged section dimension as device source.
    std::string expr_str_of_range_extent(ASR::array_index_t *index) {
        std::stringstream save;
        save << src.str();
        src.str("");
        emit_section_range_extent(index);
        std::string out = src.str();
        src.str("");
        src << save.str();
        return out;
    }

    // The strides, in elements, of the ranged dimensions of the section
    // last rendered by emit_array_section_pointer.
    std::vector<std::string> last_section_strides;

    // The stride of each dimension of the array `name`, when it is a view
    // whose elements are not laid out by its own extents -- a pointer to a
    // section, or a descriptor dummy handed one -- registered under the
    // keys its extents are (see dim_size_key).
    std::map<std::string, std::string> func_array_stride_params;

    bool registered_strides(const std::string &name, size_t rank,
            std::vector<std::string> &strides) {
        strides.clear();
        if (name.empty()) return false;
        for (size_t d = 0; d < rank; d++) {
            auto it = func_array_stride_params.find(dim_size_key(name, d));
            if (it == func_array_stride_params.end()) return false;
            strides.push_back(it->second);
        }
        return rank > 0;
    }

    void register_strides(const std::string &name,
            const std::vector<std::string> &strides) {
        for (size_t d = 0; d < strides.size(); d++) {
            func_array_stride_params[dim_size_key(name, d)] = strides[d];
        }
    }

    std::string last_section_size;

    // The extent of each ranged dimension of the section last rendered by
    // emit_array_section_pointer, so that a routine the section is passed to
    // can be given them one by one.
    std::vector<std::string> last_section_dim_sizes;

    // Whether `e` names a step the device pointer can express, which is a
    // step of one: absent, or folding to the literal 1. A step only known at
    // run time cannot be shown to be one, so it is not.
    static bool section_step_is_one(ASR::expr_t *step) {
        if (step == nullptr) return true;
        int64_t value = 0;
        if (!ASRUtils::extract_value(ASRUtils::expr_value(step), value)) {
            return false;
        }
        return value == 1;
    }

    // The integer kind of a subscript, which gpu_offset_term() takes into
    // account when it converts the subscript's offset to the dialect's
    // offset kind.
    static int subscript_kind(ASR::expr_t *idx) {
        return ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(idx));
    }

    // The device C type of the extents, strides and lower bounds a device
    // routine is handed beside an array dummy, which its subscripts are
    // counted by in the dialect's kind for element offsets.
    std::string offset_type() const {
        return gpu_offset_type(dialect.offset_kind());
    }

    // Emits gpu_offset_term() of the subscript `idx` and lower bound `lb`.
    void emit_offset_term(ASR::expr_t *idx, const std::string &lb) {
        auto parts = gpu_offset_term_parts(lb, subscript_kind(idx),
            dialect.offset_kind());
        src << parts.first;
        visit_expr(idx);
        src << parts.second;
    }

    // Renders an expression to device source without disturbing the output
    // being built.
    std::string expr_str(ASR::expr_t *e) {
        std::stringstream save;
        save << src.str();
        src.str("");
        visit_expr(e);
        std::string out = src.str();
        src.str("");
        src << save.str();
        return out;
    }

    // True when every extent of an array type is an expression the device
    // code can evaluate. pass_array_by_data gives an array dummy its extents
    // as arguments of their own, so nothing has to be synthesised for it.
    static bool array_extents_are_explicit(ASR::ttype_t *type) {
        ASR::ttype_t *t = ASRUtils::type_get_past_allocatable(
            ASRUtils::type_get_past_pointer(type));
        if (!ASR::is_a<ASR::Array_t>(*t)) return false;
        ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(t);
        if (arr->n_dims == 0) return false;
        for (size_t d = 0; d < arr->n_dims; d++) {
            if (!arr->m_dims[d].m_length) return false;
        }
        return true;
    }

    // True when an allocatable dummy carries no extents of its own, so the
    // routine has to be given them as arguments. An allocatable reaches the
    // device as a bare pointer, exactly like any other array dummy, and a
    // descriptor it could read its shape from does not exist there.
    static bool allocatable_needs_extent_params(ASR::ttype_t *type) {
        if (!ASRUtils::is_allocatable(type)) return false;
        ASR::ttype_t *inner = ASRUtils::type_get_past_allocatable(type);
        if (!ASR::is_a<ASR::Array_t>(*inner)) return false;
        ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(inner);
        if (arr->n_dims == 0) return false;
        return !array_extents_are_explicit(type);
    }

    // Registers the extents of an array parameter, read from the type
    // itself, so that a bound or a size of it resolves to them.
    void register_array_extents(const std::string &name,
            ASR::ttype_t *type) {
        ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(
            ASRUtils::type_get_past_allocatable(
                ASRUtils::type_get_past_pointer(type)));
        std::string total;
        for (size_t d = 0; d < arr->n_dims; d++) {
            std::string len = "(" + expr_str(arr->m_dims[d].m_length) + ")";
            func_array_size_params[dim_size_key(name, d)] = len;
            total += total.empty() ? len : (" * " + len);
        }
        func_array_size_params[name] = "(" + total + ")";
    }

    // A component of a derived-type local of device code is stored in an
    // array of its own (see gpu_device_struct_storage.cpp). Handing the
    // local to a procedure hands that array over as the component's data,
    // with its extents, as for a component of a dummy argument.
    void bind_struct_component_storage(
            ASR::StructInstanceMember_t *component, ASR::expr_t *storage) {
        std::string key = std::string(ASRUtils::symbol_name(
            ASR::down_cast<ASR::Var_t>(component->m_v)->m_v)) + "."
            + ASRUtils::symbol_name(ASRUtils::symbol_get_past_external(
                component->m_m));
        func_array_data_params[key] = expr_str(storage);
        ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(
            ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::expr_type(storage)));
        std::string total;
        for (size_t d = 0; d < arr->n_dims; d++) {
            std::string len = "(" + expr_str(arr->m_dims[d].m_length) + ")";
            if (arr->n_dims > 1) {
                func_array_size_params[dim_size_key(key, d)] = len;
            }
            func_array_lb_params[dim_size_key(key, d)] =
                get_lower_bound_str(arr, d);
            total += total.empty() ? len : (" * " + len);
        }
        func_array_size_params[key] = "(" + total + ")";
    }

    // The element count of an array type whose every extent is given, or
    // "" when one is not.
    std::string explicit_array_size_str(ASR::ttype_t *type) {
        type = ASRUtils::type_get_past_allocatable_pointer(type);
        if (!ASR::is_a<ASR::Array_t>(*type)) return "";
        ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(type);
        std::string total;
        for (size_t d = 0; d < arr->n_dims; d++) {
            if (arr->m_dims[d].m_length == nullptr) return "";
            std::string len = "(" + expr_str(arr->m_dims[d].m_length) + ")";
            total += total.empty() ? len : (" * " + len);
        }
        return total.empty() ? "" : "(" + total + ")";
    }

    // True when the callee's signature carries a synthesised size parameter
    // for this argument.
    bool formal_has_size_param(ASR::Function_t *fn, size_t arg_idx) {
        if (!fn || arg_idx >= fn->n_args) return true;
        ASR::Variable_t *farg = ASR::down_cast<ASR::Variable_t>(
            ASR::down_cast<ASR::Var_t>(fn->m_args[arg_idx])->m_v);
        return !array_extents_are_explicit(farg->m_type);
    }

    // A bound the device code cannot read. An array reaches the device as a
    // bare pointer, so a bound of it has to be an expression the device code
    // can evaluate; when it is not, say so instead of writing a comment
    // where the expression belongs.
    void unresolved_upper_bound(const Location &loc,
            const std::string &name) {
        std::string what = name.empty()
            ? std::string("an array")
            : ("'" + name + "'");
        throw CodeGenError("cannot determine the upper bound of " + what
            + " on the gpu", loc);
    }

    // Emit the total size of an array expression (product of dimensions).
    // Used at function call sites to pass array sizes for DescriptorArray
    // parameters that are represented as device pointers.
    void emit_array_size_expr(ASR::expr_t *expr) {
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*expr)) {
            expr = ASR::down_cast<ASR::ArrayPhysicalCast_t>(expr)->m_arg;
        }
        ASR::ttype_t *type = ASRUtils::type_get_past_allocatable(
            ASRUtils::expr_type(expr));
        // Pointer(Array) — lookup the associated section size
        if (ASR::is_a<ASR::Pointer_t>(*type)) {
            ASR::ttype_t *inner = ASR::down_cast<ASR::Pointer_t>(type)->m_type;
            if (ASR::is_a<ASR::Array_t>(*inner)) {
                if (ASR::is_a<ASR::Var_t>(*expr)) {
                    std::string name = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(expr)->m_v);
                    auto it = ptr_section_sizes.find(name);
                    if (it != ptr_section_sizes.end()) {
                        src << it->second;
                        return;
                    }
                    auto it2 = func_array_size_params.find(name);
                    if (it2 != func_array_size_params.end()) {
                        src << it2->second;
                        return;
                    }
                    auto it3 = alloc_array_size_exprs.find(name);
                    if (it3 != alloc_array_size_exprs.end()) {
                        src << it3->second;
                        return;
                    }
                }
                if (ASR::is_a<ASR::StructInstanceMember_t>(*expr)) {
                    emit_struct_member_array_size(expr);
                    return;
                }
                src << "/* unknown pointer-array size */";
                return;
            }
        }
        if (ASR::is_a<ASR::Array_t>(*type)) {
            ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(type);
            bool first_d = true;
            src << "(";
            for (size_t d = 0; d < arr->n_dims; d++) {
                if (arr->m_dims[d].m_length) {
                    if (!first_d) src << " * ";
                    first_d = false;
                    visit_expr(arr->m_dims[d].m_length);
                }
            }
            if (first_d) src << "0";
            src << ")";
        } else if (ASR::is_a<ASR::Var_t>(*expr)) {
            std::string name = ASRUtils::symbol_name(
                ASR::down_cast<ASR::Var_t>(expr)->m_v);
            auto it = func_array_size_params.find(name);
            if (it != func_array_size_params.end()) {
                src << it->second;
            } else {
                src << "/* unknown array size */";
            }
        } else {
            src << "/* unknown array size */";
        }
    }

    // Emit array size arguments for a function call. For
    // DescriptorArray formal parameters with null dimension lengths,
    // emits per-dimension sizes; otherwise emits a single total size.
    void emit_array_size_args_for_call(ASR::expr_t *actual_arg,
            ASR::Function_t *fn, size_t arg_idx) {
        if (fn && arg_idx < fn->n_args) {
            ASR::Variable_t *farg = ASR::down_cast<ASR::Variable_t>(
                ASR::down_cast<ASR::Var_t>(fn->m_args[arg_idx])->m_v);
            ASR::ttype_t *ftype = ASRUtils::type_get_past_allocatable(
                ASRUtils::type_get_past_pointer(farg->m_type));
            if (ASR::is_a<ASR::Array_t>(*ftype)) {
                ASR::Array_t *farr = ASR::down_cast<ASR::Array_t>(ftype);
                if (farr->m_physical_type
                        == ASR::array_physical_typeType::DescriptorArray) {
                    bool has_null = false;
                    for (size_t d = 0; d < farr->n_dims; d++) {
                        if (!farr->m_dims[d].m_length) {
                            has_null = true;
                            break;
                        }
                    }
                    if (has_null) {
                        std::vector<std::string> extents;
                        if (!per_dim_size_strs(actual_arg, farr, extents)) {
                            emit_array_size_expr(actual_arg);
                            return;
                        }
                        for (size_t d = 0; d < extents.size(); d++) {
                            if (d > 0) src << ", ";
                            src << extents[d];
                        }
                        emit_descriptor_strides_for_call(actual_arg,
                            extents);
                        return;
                    }
                }
            }
        }
        emit_array_size_expr(actual_arg);
    }

    // The strides of the actual argument handed to a descriptor dummy, one
    // per dimension: those a strided view was registered with, or the
    // column-major products of the extents of a contiguous array.
    void emit_descriptor_strides_for_call(ASR::expr_t *actual_arg,
            const std::vector<std::string> &extents) {
        std::string key = array_shape_key(actual_arg);
        std::vector<std::string> strides;
        if (!registered_strides(key, extents.size(), strides)) {
            strides.clear();
            std::string stride = "1";
            for (size_t d = 0; d < extents.size(); d++) {
                strides.push_back(stride);
                stride = stride == "1" ? "(" + extents[d] + ")"
                    : "(" + stride + " * (" + extents[d] + "))";
            }
        }
        for (const std::string &stride : strides) src << ", " << stride;
    }

    // Emit the extents an allocatable dummy needs, one per dimension, at a
    // call site.
    void emit_allocatable_extent_args(ASR::expr_t *actual_arg,
            ASR::Function_t *fn, size_t arg_idx) {
        ASR::Array_t *farr = ASR::down_cast<ASR::Array_t>(
            ASRUtils::type_get_past_allocatable(
                ASRUtils::symbol_type(ASR::down_cast<ASR::Var_t>(
                    fn->m_args[arg_idx])->m_v)));
        emit_per_dim_sizes_for_call(actual_arg, farr);
    }

    // Emit per-dimension size arguments at a call site for a
    // DescriptorArray formal parameter with null dimension lengths.
    void emit_per_dim_sizes_for_call(ASR::expr_t *actual_arg,
            ASR::Array_t *formal_arr) {
        std::vector<std::string> extents;
        if (!per_dim_size_strs(actual_arg, formal_arr, extents)) {
            // Fallback: single total size
            emit_array_size_expr(actual_arg);
            return;
        }
        for (size_t d = 0; d < extents.size(); d++) {
            if (d > 0) src << ", ";
            src << extents[d];
        }
    }

    // The extent of each dimension of the formal `formal_arr` the actual
    // argument gives it, as device source; false when the actual is not
    // an array.
    bool per_dim_size_strs(ASR::expr_t *actual_arg,
            ASR::Array_t *formal_arr, std::vector<std::string> &extents) {
        // Unwrap ArrayPhysicalCast
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*actual_arg)) {
            actual_arg = ASR::down_cast<ASR::ArrayPhysicalCast_t>(
                actual_arg)->m_arg;
        }
        ASR::ttype_t *atype = ASRUtils::expr_type(actual_arg);
        ASR::ttype_t *inner = ASRUtils::type_get_past_allocatable(
            ASRUtils::type_get_past_pointer(atype));
        if (!ASR::is_a<ASR::Array_t>(*inner)) return false;
        ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(inner);
        std::stringstream out;
        out.swap(src);
        for (size_t d = 0; d < formal_arr->n_dims; d++) {
            src.str("");
            if (d < arr->n_dims && arr->m_dims[d].m_length) {
                visit_expr(arr->m_dims[d].m_length);
            } else if (ASR::is_a<ASR::Var_t>(*actual_arg)) {
                // Assumed-shape: use __size_var_dimN from kernel
                ASR::symbol_t *vsym =
                    ASRUtils::symbol_get_past_external(
                        ASR::down_cast<ASR::Var_t>(actual_arg)->m_v);
                std::string vname = ASRUtils::symbol_name(vsym);
                const ASR::gpu_kernel_argument_t *extent =
                    array_extent_params.find(vsym, d);
                auto dit = func_array_size_params.find(
                    dim_size_key(vname, d));
                auto sect = ptr_section_dim_sizes.find(vname);
                if (extent) {
                    src << kernel_parameter(extent);
                } else if (dit != func_array_size_params.end()) {
                    src << dit->second;
                } else if (sect != ptr_section_dim_sizes.end()
                        && d < sect->second.size()) {
                    src << sect->second[d];
                } else if (std::string extent_in_workspace =
                        workspace_dim_str(vsym, d); !extent_in_workspace.empty()) {
                    src << extent_in_workspace;
                } else if (local_alloc_arrays.count(vsym)) {
                    auto ait = alloc_array_sizes.find(vname);
                    if (ait != alloc_array_sizes.end()) {
                        src << ait->second;
                    } else {
                        auto eit = alloc_array_size_exprs.find(
                            vname);
                        if (eit != alloc_array_size_exprs.end()) {
                            src << eit->second;
                        } else {
                            src << GpuNames::dim_size(vname, d);
                        }
                    }
                } else {
                    src << GpuNames::dim_size(vname, d);
                }
            } else if (ASR::is_a<ASR::StructInstanceMember_t>(
                    *actual_arg)) {
                emit_struct_member_array_size_dim(actual_arg,
                    (int64_t)(d + 1));
            } else {
                src << "0";
            }
            extents.push_back(src.str());
        }
        out.swap(src);
        return true;
    }

    // Rank of an allocatable array component, or 0 when it is not one.
    static size_t struct_member_rank(ASR::Variable_t *mv) {
        return gpu_struct_member_rank(mv);
    }

    // Rank of the component a StructInstanceMember selects.
    static size_t struct_member_rank(ASR::symbol_t *m) {
        ASR::symbol_t *ms = ASRUtils::symbol_get_past_external(m);
        if (!ASR::is_a<ASR::Variable_t>(*ms)) return 0;
        return gpu_struct_member_rank(ASR::down_cast<ASR::Variable_t>(ms));
    }

    // The sizes buffer of an allocatable component of a struct-array kernel
    // argument holds `2 * rank` entries per element (see
    // device_launch_expand.cpp): the extent of each dimension, then its
    // lower bound. These render the extent and the lower bound of one
    // dimension and the element count of a whole element out of it.
    static std::string struct_member_extent_expr(
            const std::string &sizes_param, const std::string &idx_str,
            size_t rank, size_t d) {
        return sizes_param + "[(" + idx_str + ") * "
            + std::to_string(2 * rank) + " + " + std::to_string(d) + "]";
    }

    static std::string struct_member_lower_bound_expr(
            const std::string &sizes_param, const std::string &idx_str,
            size_t rank, size_t d) {
        return struct_member_extent_expr(sizes_param, idx_str, rank,
            rank + d);
    }

    static std::string struct_member_total_size_expr(
            const std::string &sizes_param, const std::string &idx_str,
            size_t rank) {
        if (rank <= 1) {
            return struct_member_extent_expr(sizes_param, idx_str, rank, 0);
        }
        std::string res;
        for (size_t d = 0; d < rank; d++) {
            if (d > 0) res += " * ";
            res += struct_member_extent_expr(sizes_param, idx_str, rank, d);
        }
        return "(" + res + ")";
    }

    // What separates an array from the dimension of it that a
    // func_array_size_params entry describes.
    static constexpr const char *dim_key_mark = "__dim";

    // Key under which the extent of dimension `d` (0-based) of an array is
    // registered in func_array_size_params. `base_key` is the array's own
    // name, or "struct.component" for an allocatable component of a struct
    // argument.
    static std::string dim_size_key(const std::string &base_key, size_t d) {
        return base_key + dim_key_mark + std::to_string(d + 1);
    }

    // The array a per-dimension entry belongs to, and which dimension of it
    // the entry is. This is the only place a key is read back apart, so it
    // can only read what dim_size_key wrote; `false` for a key that is not
    // a per-dimension entry at all.
    static bool dim_size_key_parts(const std::string &key,
            std::string &base_key, size_t &d) {
        std::string mark(dim_key_mark);
        size_t at = key.rfind(mark);
        if (at == std::string::npos) return false;
        size_t digits = at + mark.size();
        if (digits >= key.size()) return false;
        int64_t n = 0;
        for (size_t i = digits; i < key.size(); i++) {
            if (key[i] < '0' || key[i] > '9') return false;
            n = n * 10 + (key[i] - '0');
        }
        if (n < 1) return false;
        base_key = key.substr(0, at);
        d = (size_t)(n - 1);
        return true;
    }

    // Let the extents registered for `from` describe `to` as well, one
    // dimension at a time. A pointer bound to an array, or a local copy of
    // a dummy, reads its extents from the array it stands for; the entries
    // are found by the key shape above rather than by scanning for a
    // spelling, so the two sides cannot disagree about what a key looks
    // like.
    void copy_dim_size_keys(const std::string &from, const std::string &to) {
        std::vector<std::pair<std::string, std::string>> copied;
        for (auto &entry : func_array_size_params) {
            std::string base;
            size_t d = 0;
            if (!dim_size_key_parts(entry.first, base, d)) continue;
            if (base != from) continue;
            copied.push_back({dim_size_key(to, d), entry.second});
        }
        for (auto &e : copied) {
            func_array_size_params[e.first] = e.second;
        }
        copied.clear();
        for (auto &entry : func_array_lb_params) {
            std::string base;
            size_t d = 0;
            if (!dim_size_key_parts(entry.first, base, d)) continue;
            if (base != from) continue;
            copied.push_back({dim_size_key(to, d), entry.second});
        }
        for (auto &e : copied) {
            func_array_lb_params[e.first] = e.second;
        }
        copied.clear();
        for (auto &entry : func_array_stride_params) {
            std::string base;
            size_t d = 0;
            if (!dim_size_key_parts(entry.first, base, d)) continue;
            if (base != from) continue;
            copied.push_back({dim_size_key(to, d), entry.second});
        }
        for (auto &e : copied) {
            func_array_stride_params[e.first] = e.second;
        }
    }

    // The key the shape of an array designator is registered under: the
    // name of a variable, or "var.member" for a component of one.
    static std::string array_shape_key(ASR::expr_t *e) {
        while (e && ASR::is_a<ASR::ArrayPhysicalCast_t>(*e)) {
            e = ASR::down_cast<ASR::ArrayPhysicalCast_t>(e)->m_arg;
        }
        if (e == nullptr) return "";
        if (ASR::is_a<ASR::Var_t>(*e)) {
            return ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(e)->m_v);
        }
        if (ASR::is_a<ASR::StructInstanceMember_t>(*e)) {
            ASR::StructInstanceMember_t *sm =
                ASR::down_cast<ASR::StructInstanceMember_t>(e);
            if (!ASR::is_a<ASR::Var_t>(*sm->m_v)) return "";
            return std::string(ASRUtils::symbol_name(
                ASR::down_cast<ASR::Var_t>(sm->m_v)->m_v)) + "."
                + ASRUtils::symbol_name(
                    ASRUtils::symbol_get_past_external(sm->m_m));
        }
        return "";
    }

    // The lower bound of dimension `d` of the deferred-shape array `e`: a
    // component of an element of an array of a derived type reads it from
    // the sizes buffer of the component, anything else from what is
    // registered under its shape key.
    std::string deferred_lower_bound_str(ASR::expr_t *e, ASR::Array_t *arr,
            size_t d) {
        ASR::expr_t *v = e;
        while (v && ASR::is_a<ASR::ArrayPhysicalCast_t>(*v)) {
            v = ASR::down_cast<ASR::ArrayPhysicalCast_t>(v)->m_arg;
        }
        if (v && ASR::is_a<ASR::StructInstanceMember_t>(*v)) {
            ASR::StructInstanceMember_t *sm =
                ASR::down_cast<ASR::StructInstanceMember_t>(v);
            if (ASR::is_a<ASR::ArrayItem_t>(*sm->m_v)) {
                ASR::ArrayItem_t *arr_ai =
                    ASR::down_cast<ASR::ArrayItem_t>(sm->m_v);
                if (ASR::is_a<ASR::Var_t>(*arr_ai->m_v)) {
                    const GpuComponentLayout *component =
                        struct_components.find(ASR::down_cast<ASR::Var_t>(
                            arr_ai->m_v)->m_v, sm->m_m);
                    std::string idx_str =
                        struct_array_element_index_str(arr_ai);
                    if (component && component->sizes && !idx_str.empty()) {
                        return struct_member_lower_bound_expr(
                            kernel_parameter(component->sizes), idx_str,
                            component->rank, d);
                    }
                }
            }
        }
        return get_lower_bound_str(arr, d, array_shape_key(e));
    }

    // A name bound to the component `key` ("var.member") has its shape:
    // its element count, and the extent and lower bound of each dimension.
    void bind_component_alias(const std::string &key,
            const std::string &alias) {
        auto it = func_array_size_params.find(key);
        if (it != func_array_size_params.end()
                && !func_array_size_params.count(alias)) {
            func_array_size_params[alias] = it->second;
        }
        copy_dim_size_keys(key, alias);
    }

    // The tables above are keyed by name, so an entry about a variable a
    // block declares holds only while that block is emitted, as the
    // declaration the block emits does. Two blocks may declare variables of
    // one name -- a routine inlined twice brings two copies of its locals --
    // and an entry the first left behind would describe the second's
    // variable; a variable of the block may also hide one of the same name
    // outside it, whose entries return once the block is closed.
    class BlockNameScope {
        ASRToGpuCVisitor &v;
        SymbolTable *block;
        std::vector<std::pair<std::map<std::string, std::string>*,
            std::map<std::string, std::string>>> hidden;

        std::vector<std::map<std::string, std::string>*> tables() {
            return {&v.func_array_size_params, &v.func_array_data_params};
        }

        // Whether `key` describes a variable `block` declares: its name,
        // "var.member" for a component of it, either with the mark of one
        // dimension.
        bool declared_in_block(const std::string &key) const {
            std::string base = key.substr(0, key.find('.'));
            std::string array;
            size_t d = 0;
            if (dim_size_key_parts(base, array, d)) base = array;
            return block->get_symbol(base) != nullptr;
        }

        std::map<std::string, std::string> take_block_entries(
                std::map<std::string, std::string> &table) const {
            std::map<std::string, std::string> taken;
            for (auto it = table.begin(); it != table.end();) {
                if (declared_in_block(it->first)) {
                    taken.insert(*it);
                    it = table.erase(it);
                } else {
                    ++it;
                }
            }
            return taken;
        }
    public:
        BlockNameScope(ASRToGpuCVisitor &v, SymbolTable *block)
                : v(v), block(block) {
            for (auto *table : tables()) {
                hidden.push_back({table, take_block_entries(*table)});
            }
        }
        ~BlockNameScope() {
            for (auto &h : hidden) {
                take_block_entries(*h.first);
                h.first->insert(h.second.begin(), h.second.end());
            }
        }
    };

    // Name of the kernel/function parameter holding that extent.
    static std::string struct_member_dim_param(const std::string &var_name,
            const std::string &mem_name, size_t d) {
        return GpuNames::member_dim_size(var_name, mem_name, d);
    }

    // The constant `dim` of a size() call, or -1 when absent or not a
    // compile-time constant.
    static int64_t constant_dim(ASR::expr_t *dim) {
        if (!dim) return -1;
        int64_t value = 0;
        if (!ASRUtils::extract_value(ASRUtils::expr_value(dim), value)) {
            return -1;
        }
        return value;
    }

    // Zero-based index of the element that `arr_ai` selects out of a kernel
    // argument that is an array of a derived type, as a device expression.
    // The host lays the flattened component buffers out in array element
    // order, so an array of any rank is addressed by the column-major
    // position of the element, the same one the host counted by.
    // Returns an empty string when the selection cannot be rendered, in
    // which case the caller must not emit an index at all: the flattened
    // component buffers are addressed through this index, so guessing one
    // would read another element's data.
    std::string struct_array_element_index_str(ASR::ArrayItem_t *arr_ai) {
        if (arr_ai->n_args == 0) return "";
        for (size_t d = 0; d < arr_ai->n_args; d++) {
            if (arr_ai->m_args[d].m_right == nullptr
                    && arr_ai->m_args[d].m_left == nullptr) {
                return "";
            }
        }
        std::stringstream saved;
        saved.swap(src);
        emit_linearized_index(arr_ai, ASRUtils::expr_type(arr_ai->m_v));
        std::string out = src.str();
        saved.swap(src);
        if (out.empty()) return "";
        if (arr_ai->n_args == 1) return out;
        return "(" + out + ")";
    }

    // Zero-based offset of the element that `ai` selects inside one element
    // of the flattened data buffer of the allocatable component
    // `arr_name%mem_name`. The component is copied to the device
    // contiguously, so the offset is the column-major linearization of the
    // subscripts; every dimension but the last needs an extent, and those
    // come from the sizes buffer, which carries one entry per dimension per
    // element. Anything that cannot be linearized this way is an error
    // rather than a guess: the offset addresses a shared flat buffer, so a
    // wrong one silently reads another element's data.
    std::string struct_member_element_index_str(ASR::ArrayItem_t *ai,
            const std::string &arr_name, const std::string &mem_name,
            const std::string &arr_idx_str,
            const std::string &sizes_param) {
        ASR::Array_t *mem_arr = nullptr;
        ASR::ttype_t *mem_arr_type = ASRUtils::type_get_past_allocatable(
            ASRUtils::expr_type(ai->m_v));
        if (ASR::is_a<ASR::Array_t>(*mem_arr_type)) {
            mem_arr = ASR::down_cast<ASR::Array_t>(mem_arr_type);
        }
        size_t rank = mem_arr ? mem_arr->n_dims : 0;
        std::string what = "`" + arr_name + "%" + mem_name + "`";
        if (rank == 0 || ai->n_args != rank) {
            throw CodeGenError("gpu offload: " + what + " is indexed with "
                + std::to_string(ai->n_args) + " subscripts but has rank "
                + std::to_string(rank) + ", which a gpu kernel cannot "
                "linearize", ai->base.base.loc);
        }
        if (rank > 1 && sizes_param.empty()) {
            throw CodeGenError("gpu offload: the extents of the rank-"
                + std::to_string(rank) + " component " + what
                + " are not available inside a gpu kernel",
                ai->base.base.loc);
        }
        std::vector<std::string> subscripts;
        std::vector<int> subscript_kinds;
        for (size_t d = 0; d < ai->n_args; d++) {
            ASR::expr_t *idx = ai->m_args[d].m_right
                ? ai->m_args[d].m_right : ai->m_args[d].m_left;
            if (!idx) {
                throw CodeGenError("gpu offload: dimension "
                    + std::to_string(d + 1) + " of " + what
                    + " has no subscript a gpu kernel can evaluate",
                    ai->base.base.loc);
            }
            subscripts.push_back(expr_str(idx));
            subscript_kinds.push_back(subscript_kind(idx));
        }
        return gpu_linearized_index_str(subscripts, subscript_kinds,
            [&](size_t d) {
                if (sizes_param.empty()) return std::string("1");
                return struct_member_lower_bound_expr(sizes_param,
                    arr_idx_str, rank, d);
            },
            [&](size_t d) {
                return struct_member_extent_expr(sizes_param, arr_idx_str,
                    rank, d);
            }, dialect.offset_kind());
    }

    // Emit the array size for a StructInstanceMember expression whose
    // allocatable member has dynamic size. For array-of-struct elements
    // like t(i)%v, reads from __sizes_arr_member[idx]. For single
    // struct variables like s%v, reads from func_array_size_params.
    void emit_struct_member_array_size(ASR::expr_t *sim_expr,
            ASR::expr_t *dim = nullptr) {
        emit_struct_member_array_size_dim(sim_expr, constant_dim(dim));
    }

    // `dim_value` is the one-based dimension whose extent is wanted, or -1
    // for the element count of the whole component.
    void emit_struct_member_array_size_dim(ASR::expr_t *sim_expr,
            int64_t dim_value) {
        ASR::StructInstanceMember_t *sm =
            ASR::down_cast<ASR::StructInstanceMember_t>(sim_expr);
        std::string mem_name = ASRUtils::symbol_name(
            ASRUtils::symbol_get_past_external(sm->m_m));
        if (ASR::is_a<ASR::ArrayItem_t>(*sm->m_v)) {
            ASR::ArrayItem_t *arr_ai =
                ASR::down_cast<ASR::ArrayItem_t>(sm->m_v);
            if (ASR::is_a<ASR::Var_t>(*arr_ai->m_v)) {
                std::string arr_name = ASRUtils::symbol_name(
                    ASR::down_cast<ASR::Var_t>(arr_ai->m_v)->m_v);
                const GpuComponentLayout *component =
                    struct_components.find(
                        ASR::down_cast<ASR::Var_t>(arr_ai->m_v)->m_v,
                        sm->m_m);
                std::string idx_str =
                    struct_array_element_index_str(arr_ai);
                if (component && component->sizes && !idx_str.empty()) {
                    std::string buffer = kernel_parameter(component->sizes);
                    size_t rank = component->rank;
                    if (dim_value > 0 && (size_t)dim_value <= rank) {
                        src << struct_member_extent_expr(buffer,
                            idx_str, rank, (size_t)(dim_value - 1));
                    } else {
                        src << struct_member_total_size_expr(
                            buffer, idx_str, rank);
                    }
                    return;
                }
            }
        } else if (ASR::is_a<ASR::Var_t>(*sm->m_v)) {
            std::string struct_name = ASRUtils::symbol_name(
                ASR::down_cast<ASR::Var_t>(sm->m_v)->m_v);
            std::string key = struct_name + "." + mem_name;
            if (dim_value > 0) {
                auto dit = func_array_size_params.find(
                    dim_size_key(key, (size_t)(dim_value - 1)));
                if (dit != func_array_size_params.end()) {
                    src << dit->second;
                    return;
                }
            }
            auto sit = func_array_size_params.find(key);
            if (sit != func_array_size_params.end()) {
                src << sit->second;
                return;
            }
        }
        src << "/* unknown struct member size */";
    }

    // Emit interleaved data pointer and size arguments for each
    // allocatable array member of a struct-typed function/subroutine
    // call argument, matching the parameter order in emit_function_def:
    // (data_member1, size_member1, data_member2, size_member2, ...)
    void emit_struct_member_args_interleaved(ASR::expr_t *expr,
            ASR::Function_t *callee, size_t argument) {
        if (callee && argument < callee->n_args &&
                gpu_struct_has_component_arguments(*callee,
                    ASR::down_cast<ASR::Var_t>(
                        callee->m_args[argument])->m_v)) {
            return;
        }
        ASR::Variable_t *var = nullptr;
        std::string var_name;
        if (ASR::is_a<ASR::Var_t>(*expr)) {
            ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(expr)->m_v;
            sym = ASRUtils::symbol_get_past_external(sym);
            if (ASR::is_a<ASR::Variable_t>(*sym)) {
                var = ASR::down_cast<ASR::Variable_t>(sym);
                var_name = var->m_name;
            }
        } else if (ASR::is_a<ASR::ArrayItem_t>(*expr)) {
            // Handle array-of-struct element: a(i)
            ASR::ArrayItem_t *ai = ASR::down_cast<ASR::ArrayItem_t>(expr);
            if (ASR::is_a<ASR::Var_t>(*ai->m_v)) {
                ASR::symbol_t *arr_sym =
                    ASR::down_cast<ASR::Var_t>(ai->m_v)->m_v;
                arr_sym = ASRUtils::symbol_get_past_external(arr_sym);
                if (!ASR::is_a<ASR::Variable_t>(*arr_sym)) return;
                ASR::Variable_t *arr_var =
                    ASR::down_cast<ASR::Variable_t>(arr_sym);
                if (!arr_var->m_type_declaration) return;
                ASR::symbol_t *st_sym =
                    ASRUtils::symbol_get_past_external(
                        arr_var->m_type_declaration);
                if (!ASR::is_a<ASR::Struct_t>(*st_sym)) return;
                ASR::Struct_t *st =
                    ASR::down_cast<ASR::Struct_t>(st_sym);
                std::string arr_name(arr_var->m_name);
                // Column-major position of the element, the one the
                // host counted the flattened buffers out by.
                std::string idx_str =
                    struct_array_element_index_str(ai);
                if (idx_str.empty()) {
                    throw CodeGenError("gpu offload: the element of `"
                        + arr_name + "` passed here cannot be addressed "
                        "inside a gpu kernel", ai->base.base.loc);
                }
                // A member inherited from a type this one extends is
                // stored and handed over exactly like one of its own.
                for (auto &described : gpu_decomposed_components(st)) {
                    std::string mem_name = described.name();
                    ASR::Variable_t *mv = ASR::down_cast<ASR::Variable_t>(
                        described.component);
                    std::string key = arr_name + "."
                        + mem_name;
                    std::string data;
                    const GpuComponentLayout *component =
                        struct_components.find(&arr_var->base, &mv->base);
                    bool has_data = struct_member_data_param(
                        component, key, data);
                    if (has_data && component && component->offsets) {
                        src << ", " << data << " + "
                            << kernel_parameter(component->offsets) << "["
                            << idx_str << "]";
                    } else {
                        src << ", " << GpuNames::member_data(arr_name,
                            mem_name);
                    }
                    size_t rank = struct_member_rank(mv);
                    if (component && component->sizes) {
                        std::string buffer =
                            kernel_parameter(component->sizes);
                        src << ", " << struct_member_total_size_expr(
                            buffer, idx_str, rank);
                        // Per-dimension extents, matching the callee
                        // signature. They come from the same buffer, one
                        // entry per dimension of this element.
                        for (size_t d = 0; rank > 1 && d < rank; d++) {
                            src << ", " << struct_member_extent_expr(
                                buffer, idx_str, rank, d);
                        }
                    } else {
                        src << ", " << GpuNames::member_size(arr_name,
                            mem_name);
                        for (size_t d = 0; rank > 1 && d < rank; d++) {
                            src << ", " << struct_member_dim_param(
                                arr_name, mem_name, d);
                        }
                    }
                    emit_component_lower_bounds(component, idx_str, key,
                        rank);
                }
                return;
            }
        }
        if (!var || !var->m_type_declaration) return;
        ASR::symbol_t *st_sym =
            ASRUtils::symbol_get_past_external(var->m_type_declaration);
        if (!ASR::is_a<ASR::Struct_t>(*st_sym)) return;
        ASR::Struct_t *st = ASR::down_cast<ASR::Struct_t>(st_sym);

        auto arr_it = struct_from_array_elem.find(var_name);

        // A member inherited from a type this one extends is
        // stored and handed over exactly like one of its own.
        for (auto &described : gpu_decomposed_components(st)) {
            std::string mem_name = described.name();
            ASR::Variable_t *mv = ASR::down_cast<ASR::Variable_t>(
                described.component);

            // Emit data pointer for this member
            if (arr_it != struct_from_array_elem.end()) {
                std::string arr_name = arr_it->second.first;
                std::string idx_str = arr_it->second.second;
                std::string key = arr_name + "." + mem_name;
                std::string data;
                const GpuComponentLayout *component =
                    struct_components.find(arr_name, &mv->base);
                bool has_data = struct_member_data_param(
                    component, key, data);
                if (has_data && component && component->offsets) {
                    src << ", " << data << " + "
                        << kernel_parameter(component->offsets) << "["
                        << idx_str << "]";
                } else {
                    src << ", " << GpuNames::member_data(var_name,
                        mem_name);
                }
            } else {
                std::string key = var_name + "." + mem_name;
                std::string data;
                if (struct_member_data_param(
                        struct_components.find(&var->base,
                            &mv->base), key, data)) {
                    src << ", " << data;
                } else {
                    const std::string *entry = component_entry_by_member(
                        func_array_data_params, mem_name, "device buffer",
                        expr->base.loc);
                    if (entry) {
                        src << ", " << *entry;
                    } else {
                        src << ", " << GpuNames::member_data(var_name,
                            mem_name);
                    }
                }
            }

            // Emit size for this member
            size_t rank = struct_member_rank(mv);
            if (arr_it != struct_from_array_elem.end()) {
                std::string arr_name = arr_it->second.first;
                std::string idx_str = arr_it->second.second;
                const GpuComponentLayout *component =
                    struct_components.find(arr_name, &mv->base);
                if (component && component->sizes) {
                    src << ", " << struct_member_total_size_expr(
                        kernel_parameter(component->sizes), idx_str, rank);
                } else {
                    src << ", " << GpuNames::member_size(var_name,
                        mem_name);
                }
            } else {
                std::string key = var_name + "." + mem_name;
                auto it = func_array_size_params.find(key);
                if (it != func_array_size_params.end()) {
                    src << ", " << it->second;
                } else {
                    const std::string *entry = component_entry_by_member(
                        func_array_size_params, mem_name, "element count",
                        expr->base.loc);
                    if (entry) {
                        src << ", " << *entry;
                    } else {
                        src << ", " << GpuNames::member_size(var_name,
                            mem_name);
                    }
                }
            }

            // Per-dimension extents, matching the callee signature
            if (rank > 1 && arr_it != struct_from_array_elem.end()) {
                std::string arr_name = arr_it->second.first;
                std::string idx_str = arr_it->second.second;
                const GpuComponentLayout *component =
                    struct_components.find(arr_name, &mv->base);
                if (!component || !component->sizes) {
                    throw CodeGenError("gpu offload: the extents of the "
                        "rank-" + std::to_string(rank) + " component `"
                        + mem_name + "` of `" + arr_name + "` are not "
                        "available inside a gpu kernel");
                }
                for (size_t d = 0; d < rank; d++) {
                    src << ", " << struct_member_extent_expr(
                        kernel_parameter(component->sizes), idx_str,
                        rank, d);
                }
            } else if (rank > 1) {
                std::string key = var_name + "." + mem_name;
                for (size_t d = 0; d < rank; d++) {
                    auto dit = func_array_size_params.find(
                        dim_size_key(key, d));
                    if (dit != func_array_size_params.end()) {
                        src << ", " << dit->second;
                    } else {
                        src << ", " << struct_member_dim_param(
                            var_name, mem_name, d);
                    }
                }
            }

            // The lower bound of each dimension, matching the callee
            // signature.
            if (arr_it != struct_from_array_elem.end()) {
                std::string arr_name = arr_it->second.first;
                emit_component_lower_bounds(
                    struct_components.find(arr_name, &mv->base),
                    arr_it->second.second, arr_name + "." + mem_name, rank);
            } else {
                emit_component_lower_bounds(nullptr, "",
                    var_name + "." + mem_name, rank);
            }
        }
    }

    // The lower bounds of a component, one argument per dimension: those
    // of the element `element_index` of an array of a derived type in its
    // sizes buffer, or those registered under `key` ("var.member").
    void emit_component_lower_bounds(const GpuComponentLayout *component,
            const std::string &element_index, const std::string &key,
            size_t rank) {
        for (size_t d = 0; d < rank; d++) {
            if (component && component->sizes && !element_index.empty()) {
                src << ", " << struct_member_lower_bound_expr(
                    kernel_parameter(component->sizes), element_index,
                    rank, d);
                continue;
            }
            auto it = func_array_lb_params.find(dim_size_key(key, d));
            src << ", " << (it != func_array_lb_params.end()
                ? it->second : std::string("1"));
        }
    }


    bool needs_erf_helper = false;
    bool needs_erfc_helper = false;
    bool needs_erfc_scaled_helper = false;
    bool needs_erfc_scaled_f64_helper = false;
    bool needs_lane_reduce_helper = false;
    bool needs_wide_load_helper = false;
    bool needs_reduce_combine_helper = false;
    std::map<int64_t, ASR::ttype_t*> integer_power_types;

    void scan_for_math_helpers(const ASR::TranslationUnit_t &tu) {
        GpuMathHelperScanner scanner;
        for (auto &item : tu.m_symtab->get_scope()) {
            if (ASRUtils::is_device_kernel(item.second)) {
                scanner.visit_symbol(*item.second);
                // The device functions of a kernel can be declared outside
                // it, and are emitted with it.
                const ASR::Function_t *kernel =
                    ASR::down_cast<ASR::Function_t>(item.second);
                for (size_t i = 0; i < kernel->m_gpu->n_device_functions;
                        i++) {
                    scanner.visit_symbol(
                        *kernel->m_gpu->m_device_functions[i]);
                }
            }
        }
        needs_erf_helper = scanner.needs_erf;
        needs_erfc_helper = scanner.needs_erfc;
        needs_erfc_scaled_helper = scanner.needs_erfc_scaled;
        needs_erfc_scaled_f64_helper = scanner.needs_erfc_scaled_f64;
        needs_lane_reduce_helper = scanner.needs_lane_reduce;
        needs_wide_load_helper = scanner.needs_wide_load;
        needs_reduce_combine_helper = scanner.needs_reduce_combine;
        integer_power_types = scanner.integer_power_types;
    }

    static std::string integer_power_helper(int64_t kind) {
        return "_lf_ipow_i" + std::to_string(kind);
    }

    // An integer power, exactly, in the operands' own type: `pow` on
    // `float`s rounds results past 2**24, and could not hold an
    // integer(8) result at all. A negative exponent gives 0, except of a
    // base of 1 or -1, as integer division would.
    void emit_integer_power_helpers() {
        for (auto &[kind, type] : integer_power_types) {
            std::string t = gpu_type(type);
            src << dialect.device_fn_qualifier() << t << " "
                << integer_power_helper(kind) << "(" << t << " base, " << t
                << " exponent) {\n";
            src << "    if (exponent < 0) {\n";
            src << "        if (base == 1) return 1;\n";
            src << "        if (base == -1) return (exponent & 1) ? -1 : 1;\n";
            src << "        return 0;\n";
            src << "    }\n";
            src << "    " << t << " result = 1;\n";
            src << "    while (exponent > 0) {\n";
            src << "        if (exponent & 1) result *= base;\n";
            src << "        exponent >>= 1;\n";
            src << "        if (exponent > 0) base *= base;\n";
            src << "    }\n";
            src << "    return result;\n";
            src << "}\n\n";
        }
    }

    static std::string erfc_scaled_helper(ASR::ttype_t *type) {
        return ASRUtils::extract_kind_from_ttype_t(type) == 8
            ? "_lf_erfc_scaled_f64" : "_lf_erfc_scaled";
    }

    void emit_math_helpers() {
        emit_integer_power_helpers();
        if (needs_lane_reduce_helper) src << dialect.lane_reduce_helper();
        if (needs_wide_load_helper) src << dialect.wide_load_helper();
        if (needs_reduce_combine_helper) {
            src << dialect.reduce_combine_helper();
        }
        if (needs_erf_helper) {
            src << "// Abramowitz & Stegun approximation (7.1.26), max error ~1.5e-7\n";
            src << dialect.device_fn_qualifier()
                << "float _lf_erf(float x) {\n";
            src << "    float ax = abs(x);\n";
            src << "    float t = 1.0f / (1.0f + 0.3275911f * ax);\n";
            src << "    float y = 1.0f - (((((1.061405429f * t + (-1.453152027f)) * t) + 1.421413741f) * t + (-0.284496736f)) * t + 0.254829592f) * t * exp(-(ax * ax));\n";
            src << "    return x < 0.0f ? -y : y;\n";
            src << "}\n\n";
        }
        if (needs_erfc_helper) {
            if (!needs_erf_helper) {
                src << dialect.device_fn_qualifier()
                    << "float _lf_erf(float x) {\n";
                src << "    float ax = abs(x);\n";
                src << "    float t = 1.0f / (1.0f + 0.3275911f * ax);\n";
                src << "    float y = 1.0f - (((((1.061405429f * t + (-1.453152027f)) * t) + 1.421413741f) * t + (-0.284496736f)) * t + 0.254829592f) * t * exp(-(ax * ax));\n";
                src << "    return x < 0.0f ? -y : y;\n";
                src << "}\n\n";
            }
            src << dialect.device_fn_qualifier()
                << "float _lf_erfc(float x) {\n";
            src << "    return 1.0f - _lf_erf(x);\n";
            src << "}\n\n";
        }
        if (needs_erfc_scaled_helper) {
            // t*p(t) with t = 2/(2+x) is a minimax fit of exp(x**2)*erfc(x)
            // for all x >= 0 (relative error 3e-7 in float arithmetic);
            // for x < 0: erfc(x) = 2 - erfc(-x)
            src << dialect.device_fn_qualifier()
                << "float _lf_erfc_scaled(float x) {\n";
            src << "    float t = 2.0f / (2.0f + abs(x));\n";
            src << "    float p = 0.0423834473f;\n";
            src << "    p = p * t + (-0.231009513f);\n";
            src << "    p = p * t + 0.486497253f;\n";
            src << "    p = p * t + (-0.447348446f);\n";
            src << "    p = p * t + 0.127352431f;\n";
            src << "    p = p * t + (-0.0573491417f);\n";
            src << "    p = p * t + 0.0930326954f;\n";
            src << "    p = p * t + 0.175371572f;\n";
            src << "    p = p * t + 0.246881053f;\n";
            src << "    p = p * t + 0.282093823f;\n";
            src << "    p = p * t + 0.282094806f;\n";
            src << "    return x < 0.0f ? 2.0f * exp(x * x) - p * t : p * t;\n";
            src << "}\n\n";
        }
        if (needs_erfc_scaled_f64_helper) {
            // The method of _lfortran_derfc_scaled in the runtime. Only CUDA
            // and HIP get here, as Metal declines kernels with real(8).
            src << dialect.device_fn_qualifier()
                << "double _lf_erfc_scaled_f64(double x) {\n";
            src << "    if (x >= 10.0) {\n";
            src << "        double s = 0.5 / (x * x);\n";
            src << "        double sum = 1.0;\n";
            src << "        for (int k = 23; k >= 1; k -= 2) sum = 1.0 - k * s * sum;\n";
            src << "        return 0.56418958354775628695 / x * sum;\n";
            src << "    }\n";
            src << "    if (x < -27.0) return 2.0 * exp(x * x);\n";
            src << "    double x2 = x * x;\n";
            src << "    double e = fma(x, x, -x2);\n";
            src << "    return exp(x2) * (1.0 + e) * erfc(x);\n";
            src << "}\n\n";
        }
    }

    void visit_TranslationUnit(const ASR::TranslationUnit_t &tu) {
        dialect.emit_prologue(src);

        scan_for_math_helpers(tu);

        // Collect and emit struct definitions from all kernels once,
        // before any kernel code, to avoid redefinition errors when
        // multiple kernels reference the same struct type.
        std::set<ASR::Struct_t*> emitted_structs;
        std::vector<ASR::Struct_t*> ordered_structs;
        for (auto &item : tu.m_symtab->get_scope()) {
            if (!ASRUtils::is_device_kernel(item.second)) continue;
            ASR::Function_t &kf =
                *ASR::down_cast<ASR::Function_t>(item.second);
            for (auto &kitem : kf.m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Struct_t>(*kitem.second)) {
                    collect_structs_ordered(
                        ASR::down_cast<ASR::Struct_t>(kitem.second),
                        kf.m_symtab, emitted_structs, ordered_structs);
                }
            }
            // A derived type the kernel's routines declare a value of,
            // such as a local a constructor gives a value, is laid out on
            // the device like one handed to the kernel.
            collect_variable_structs(kf.m_symtab, emitted_structs,
                ordered_structs);
        }
        // Every kernel has its own copy of a derived type it holds. Copies
        // of one type are one device struct; two types of one name, from
        // two modules, are two, the second under a name of its own.
        std::map<std::string, std::string> bodies;
        for (ASR::Struct_t *st : ordered_structs) {
            std::string body = struct_body(st);
            std::string name = st->m_name;
            for (int n = 1; bodies.count(name) && bodies[name] != body; n++) {
                name = std::string(st->m_name) + "_" + std::to_string(n);
            }
            struct_c_names[st] = name;
            if (bodies.count(name)) continue;
            bodies[name] = body;
            src << "struct " << name << " {\n" << body << "};\n\n";
        }

        emit_math_helpers();

        emitted_funcs.clear();
        std::vector<std::string> kernel_names;
        kernel_variants.clear();
        for (auto &item : tu.m_symtab->get_scope()) {
            if (ASRUtils::is_device_kernel(item.second)) {
                ASR::Function_t *kf =
                    ASR::down_cast<ASR::Function_t>(item.second);
                kernel_names.push_back(std::string(kf->m_name));
                visit_device_kernel(*kf);
            }
        }

        dialect.emit_translation_unit_epilogue(src, kernel_names,
            kernel_variants);
    }

    // Get the device struct name for a struct-typed variable
    std::string get_struct_name(ASR::Variable_t *var) {
        if (var->m_type_declaration) {
            ASR::symbol_t *s = ASRUtils::symbol_get_past_external(
                var->m_type_declaration);
            if (ASR::is_a<ASR::Struct_t>(*s)) {
                return struct_c_name(ASR::down_cast<ASR::Struct_t>(s));
            }
        }
        return "unknown_struct";
    }

    // The device struct each derived type is emitted as.
    std::map<ASR::Struct_t*, std::string> struct_c_names;

    std::string struct_c_name(ASR::Struct_t *st) {
        auto it = struct_c_names.find(st);
        return it != struct_c_names.end() ? it->second
            : std::string(st->m_name);
    }

    bool is_struct_type(ASR::ttype_t *type) {
        return ASR::is_a<ASR::StructType_t>(
            *ASRUtils::extract_type(type));
    }

    // Get the Struct_t for a variable that is either a struct or array-of-struct
    ASR::Struct_t* get_struct_decl(ASR::Variable_t *var) {
        if (!var->m_type_declaration) return nullptr;
        ASR::symbol_t *s = ASRUtils::symbol_get_past_external(
            var->m_type_declaration);
        if (ASR::is_a<ASR::Struct_t>(*s)) {
            return ASR::down_cast<ASR::Struct_t>(s);
        }
        return nullptr;
    }

    // Check if a Struct_t has any allocatable array members, including the
    // ones inherited from the types it extends
    bool struct_has_allocatable_members(ASR::Struct_t *st) {
        return !gpu_decomposed_components(st).empty();
    }

    // The members of the device struct of a Struct symbol.
    std::string struct_body(ASR::Struct_t *st) {
        std::stringstream src;
        if (st->m_parent) {
            ASR::symbol_t *parent = ASRUtils::symbol_get_past_external(
                st->m_parent);
            if (ASR::is_a<ASR::Struct_t>(*parent)) {
                src << "    "
                    << struct_c_name(ASR::down_cast<ASR::Struct_t>(parent))
                    << " " << gpu_parent_field << ";\n";
            }
        }
        for (size_t i = 0; i < st->n_members; i++) {
            ASR::symbol_t *mem = st->m_symtab->get_symbol(st->m_members[i]);
            if (mem && ASR::is_a<ASR::Variable_t>(*mem)) {
                ASR::Variable_t *mv = ASR::down_cast<ASR::Variable_t>(mem);
                if (ASRUtils::is_allocatable(mv->m_type)) {
                    // The device does not interpret an allocatable member:
                    // an array is passed as separate device buffers, and a
                    // scalar is never read there. Emit a placeholder the
                    // size of its host representation to keep the struct
                    // layout aligned.
                    size_t words = gpu_opaque_component_words(mem);
                    src << "    long " << mv->m_name;
                    if (words > 1) src << "[" << words << "]";
                    src << ";\n";
                } else if (is_struct_type(mv->m_type)) {
                    // A component that is an array of a derived type keeps
                    // its extent: the element count is the same on the host,
                    // and a component reference into it is emitted as a
                    // subscript.
                    src << "    " << get_struct_name(mv) << " "
                        << mv->m_name;
                    if (is_array_type(mv->m_type)) {
                        src << "[" << get_total_elements(mv->m_type) << "]";
                    }
                    src << ";\n";
                } else if (is_array_type(mv->m_type)) {
                    ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(mv->m_type);
                    src << "    " << gpu_type(arr->m_type) << " "
                        << mv->m_name;
                    int64_t total = get_total_elements(mv->m_type);
                    src << "[" << total << "]";
                    src << ";\n";
                } else {
                    src << "    " << gpu_type(mv->m_type) << " "
                        << mv->m_name << ";\n";
                }
            }
        }
        return src.str();
    }

    // Static Struct type an expression is read from. Only the forms that
    // can appear as the base of a component reference are handled; anything
    // else yields nullptr.
    ASR::Struct_t* struct_of_expr(ASR::expr_t *e) {
        if (ASR::is_a<ASR::ArrayItem_t>(*e)) {
            e = ASR::down_cast<ASR::ArrayItem_t>(e)->m_v;
        }
        ASR::symbol_t *decl = nullptr;
        if (ASR::is_a<ASR::Var_t>(*e)) {
            ASR::symbol_t *v = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(e)->m_v);
            if (ASR::is_a<ASR::Variable_t>(*v)) {
                decl = ASR::down_cast<ASR::Variable_t>(v)->m_type_declaration;
            }
        } else if (ASR::is_a<ASR::StructInstanceMember_t>(*e)) {
            ASR::symbol_t *m = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_m);
            if (ASR::is_a<ASR::Variable_t>(*m)) {
                decl = ASR::down_cast<ASR::Variable_t>(m)->m_type_declaration;
            } else if (ASR::is_a<ASR::Struct_t>(*m)) {
                decl = m;
            }
        }
        if (!decl) return nullptr;
        decl = ASRUtils::symbol_get_past_external(decl);
        if (!ASR::is_a<ASR::Struct_t>(*decl)) return nullptr;
        return ASR::down_cast<ASR::Struct_t>(decl);
    }

    // Emit the parent-field selectors that lead from the static type of
    // `base` down to the type declaring `mem_name`. Emits nothing when the
    // member is declared by that type itself.
    void emit_parent_field_path(ASR::expr_t *base,
            const std::string &mem_name) {
        ASR::Struct_t *st = struct_of_expr(base);
        if (!st) return;
        int depth = struct_parent_depth(st, mem_name);
        for (int d = 0; d < depth; d++) {
            src << "." << gpu_parent_field;
        }
    }

    // The derived types of the variables of a scope and of every scope it
    // contains, collected as collect_structs_ordered does.
    void collect_variable_structs(SymbolTable *scope,
            std::set<ASR::Struct_t*> &emitted,
            std::vector<ASR::Struct_t*> &ordered) {
        for (auto &item : scope->get_scope()) {
            ASR::symbol_t *sym = item.second;
            if (ASR::is_a<ASR::Variable_t>(*sym)) {
                ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(sym);
                if (is_struct_type(var->m_type)) {
                    if (ASR::Struct_t *st = get_struct_decl(var)) {
                        collect_structs_ordered(st, scope, emitted, ordered);
                    }
                }
            } else if (ASR::is_a<ASR::Function_t>(*sym)) {
                collect_variable_structs(
                    ASR::down_cast<ASR::Function_t>(sym)->m_symtab,
                    emitted, ordered);
            } else if (ASR::is_a<ASR::Block_t>(*sym)) {
                collect_variable_structs(
                    ASR::down_cast<ASR::Block_t>(sym)->m_symtab,
                    emitted, ordered);
            } else if (ASR::is_a<ASR::AssociateBlock_t>(*sym)) {
                collect_variable_structs(
                    ASR::down_cast<ASR::AssociateBlock_t>(sym)->m_symtab,
                    emitted, ordered);
            }
        }
    }

    // Collect struct definitions in dependency order (nested structs first)
    void collect_structs_ordered(ASR::Struct_t *st, SymbolTable *scope,
            std::set<ASR::Struct_t*> &emitted,
            std::vector<ASR::Struct_t*> &ordered) {
        if (!emitted.insert(st).second) return;
        // Emit dependencies first: the parent type is an inline field of
        // this one, so it must be defined before it.
        if (st->m_parent) {
            ASR::symbol_t *parent = ASRUtils::symbol_get_past_external(
                st->m_parent);
            if (ASR::is_a<ASR::Struct_t>(*parent)) {
                collect_structs_ordered(
                    ASR::down_cast<ASR::Struct_t>(parent),
                    scope, emitted, ordered);
            }
        }
        for (size_t i = 0; i < st->n_members; i++) {
            ASR::symbol_t *mem = st->m_symtab->get_symbol(st->m_members[i]);
            if (mem && ASR::is_a<ASR::Variable_t>(*mem)) {
                ASR::Variable_t *mv = ASR::down_cast<ASR::Variable_t>(mem);
                if (is_struct_type(mv->m_type) && mv->m_type_declaration) {
                    ASR::symbol_t *inner = ASRUtils::symbol_get_past_external(
                        mv->m_type_declaration);
                    if (ASR::is_a<ASR::Struct_t>(*inner)) {
                        collect_structs_ordered(
                            ASR::down_cast<ASR::Struct_t>(inner),
                            scope, emitted, ordered);
                    }
                }
            }
        }
        ordered.push_back(st);
    }

    // Resolve a FunctionCall symbol to the actual Function ASR node
    ASR::Function_t* resolve_function(ASR::symbol_t *sym) {
        sym = ASRUtils::symbol_get_past_external(sym);
        if (ASR::is_a<ASR::Function_t>(*sym)) {
            return ASR::down_cast<ASR::Function_t>(sym);
        }
        if (ASR::is_a<ASR::StructMethodDeclaration_t>(*sym)) {
            ASR::StructMethodDeclaration_t *smd =
                ASR::down_cast<ASR::StructMethodDeclaration_t>(sym);
            return resolve_function(smd->m_proc);
        }
        return nullptr;
    }

    // Emit a Fortran function as a device function. Every array
    // parameter is qualified with the memory space its type carries, which
    // pass_gpu_memory_space settled by cloning the routine once per
    // combination of spaces its callers ask for.
    void emit_function_def(ASR::Function_t *fn,
            const std::string &device_name) {
        GpuEmissionScope emission_scope(active_scope, fn->m_symtab);
        func_array_size_params.clear();
        func_array_lb_params.clear();
        func_array_stride_params.clear();
        func_array_data_params.clear();
        func_array_params.clear();
        // A device function is emitted before the kernel that calls it
        // binds its own arguments, so whatever the previous kernel left
        // behind is still standing here. None of it describes this
        // function's parameters -- the loop below registers those -- and a
        // stale entry hit by name spells a parameter of another kernel
        // into this body, which the device compiler then rejects.
        struct_components.clear();
        array_extent_params.clear();
        struct_from_array_elem.clear();
        current_kernel_layout = nullptr;
        current_fixed_lanes = 0;
        ASR::FunctionType_t *ftype = ASR::down_cast<ASR::FunctionType_t>(
            fn->m_function_signature);
        std::string ret_type = "void";
        if (fn->m_return_var) {
            ret_type = gpu_type(ASRUtils::expr_type(fn->m_return_var));
        }
        src << dialect.device_fn_qualifier() << ret_type << " "
            << sanitize_name(device_name) << "(";
        bool first = true;
        for (size_t i = 0; i < fn->n_args; i++) {
            ASR::Variable_t *arg = ASR::down_cast<ASR::Variable_t>(
                ASR::down_cast<ASR::Var_t>(fn->m_args[i])->m_v);
            // Scalar struct-typed argument (not array-of-struct)
            if (ftype->m_arg_types[i] &&
                ASR::is_a<ASR::StructType_t>(
                    *ASRUtils::extract_type(ftype->m_arg_types[i]))
                && !is_array_type(arg->m_type)) {
                if (!first) src << ", ";
                first = false;
                // Out/InOut struct args are passed by reference to a
                // value in the calling thread's memory: a kernel copies
                // one that lives in device memory around the call (see
                // gpu_memory_space.cpp).
                if (arg->m_intent == ASR::intentType::Out ||
                    arg->m_intent == ASR::intentType::InOut) {
                    src << space_prefix(ASR::memory_spaceType::Thread)
                        << get_struct_name(arg) << "& " << arg->m_name;
                } else {
                    src << get_struct_name(arg) << " " << arg->m_name;
                }
                // Add data pointer and size parameters for allocatable array members
                if (arg->m_type_declaration &&
                        !gpu_struct_has_component_arguments(*fn, &arg->base)) {
                    ASR::symbol_t *st_sym =
                        ASRUtils::symbol_get_past_external(
                            arg->m_type_declaration);
                    if (ASR::is_a<ASR::Struct_t>(*st_sym)) {
                        ASR::Struct_t *st =
                            ASR::down_cast<ASR::Struct_t>(st_sym);
                        // A member inherited from a type this one extends is
                        // stored and handed over exactly like one of its own.
                        for (auto &described :
                                gpu_decomposed_components(st)) {
                            std::string mem_name = described.name();
                            ASR::Variable_t *mv =
                                ASR::down_cast<ASR::Variable_t>(
                                    described.component);
                            ASR::ttype_t *inner = described.type;
                            std::string key =
                                std::string(arg->m_name) + "."
                                + mem_name;
                            ASR::Array_t *mem_arr =
                                ASR::down_cast<ASR::Array_t>(inner);
                            std::string data_name =
                                GpuNames::member_data(arg->m_name,
                                    mem_name);
                            std::string elem_type_str;
                            if (is_struct_type(mem_arr->m_type)) {
                                elem_type_str = get_struct_name(mv);
                            } else {
                                elem_type_str =
                                    gpu_type(mem_arr->m_type);
                            }
                            src << ", " << global_prefix()
                                << elem_type_str
                                << "* " << data_name;
                            func_array_data_params[key] = data_name;
                            std::string size_name =
                                GpuNames::member_size(arg->m_name,
                                    mem_name);
                            src << ", " << offset_type() << " "
                                << size_name;
                            func_array_size_params[key] = size_name;
                            // Per-dimension extents, so that
                            // size(arg%member, dim) inside the function
                            // resolves to the extent rather than the
                            // total number of elements.
                            size_t rank = struct_member_rank(mv);
                            if (rank > 1) {
                                for (size_t d = 0; d < rank; d++) {
                                    std::string dim_name =
                                        struct_member_dim_param(
                                            arg->m_name, mem_name, d);
                                    src << ", " << offset_type() << " "
                                        << dim_name;
                                    func_array_size_params[
                                        dim_size_key(key, d)]
                                        = dim_name;
                                }
                            }
                            // The lower bound of each dimension.
                            for (size_t d = 0; d < rank; d++) {
                                std::string lb_name =
                                    GpuNames::member_lower_bound(
                                        arg->m_name, mem_name, d);
                                src << ", " << offset_type() << " "
                                    << lb_name;
                                func_array_lb_params[dim_size_key(key, d)]
                                    = lb_name;
                            }
                        }
                    }
                }
                continue;
            }
            if (!first) src << ", ";
            first = false;
            if (is_array_type(arg->m_type)) {
                ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(
                    ASRUtils::type_get_past_allocatable_pointer(arg->m_type));
                std::string addr_space =
                    space_prefix(arr->m_memory_space);
                std::string elem_type;
                if (is_struct_type(arr->m_type)) {
                    elem_type = get_struct_name(arg);
                } else {
                    elem_type = gpu_type(arr->m_type);
                }
                src << addr_space
                    << elem_type << "* " << arg->m_name;
                // The extents of an array dummy are arguments of their
                // own once pass_array_by_data has run, so they are read
                // from the type. Only a dummy the pass could not transform
                // still needs a size parameter synthesised here, so that
                // emit_array_section_pointer and emit_linearized_index can
                // resolve strides.
                bool desc_per_dim = false;
                bool extents_explicit =
                    array_extents_are_explicit(arg->m_type);
                if (extents_explicit) {
                    register_array_extents(std::string(arg->m_name),
                        arg->m_type);
                } else if (arr->m_physical_type
                        == ASR::array_physical_typeType::DescriptorArray
                        && arr->n_dims > 0) {
                    desc_per_dim = true;
                    std::string aname(arg->m_name);
                    for (size_t d = 0; d < arr->n_dims; d++) {
                        std::string dim_name = GpuNames::dim_size(
                            aname, d);
                        src << ", " << offset_type() << " "
                            << dim_name;
                        func_array_size_params[dim_size_key(aname, d)]
                            = dim_name;
                    }
                    // A descriptor carries how far apart the elements of
                    // each dimension are, so that the routine can be
                    // handed a section that is not contiguous.
                    std::vector<std::string> strides;
                    for (size_t d = 0; d < arr->n_dims; d++) {
                        std::string stride_name = GpuNames::dim_stride(
                            aname, d);
                        src << ", " << offset_type() << " "
                            << stride_name;
                        strides.push_back(stride_name);
                    }
                    register_strides(aname, strides);
                    // Register total size as the product
                    std::string total = GpuNames::dim_size(aname, 0);
                    for (size_t d = 1; d < arr->n_dims; d++) {
                        total += " * " + GpuNames::dim_size(aname, d);
                    }
                    func_array_size_params[aname] = "("
                        + total + ")";
                }
                if (!extents_explicit && !desc_per_dim) {
                    std::string size_name = GpuNames::array_size(
                        arg->m_name);
                    src << ", " << offset_type() << " " << size_name;
                    func_array_size_params[std::string(arg->m_name)]
                        = size_name;
                }
                if (arr->m_physical_type
                        == ASR::array_physical_typeType::FixedSizeArray
                    || (arr->m_physical_type
                        == ASR::array_physical_typeType::PointerArray
                        && (arg->m_intent == ASR::intentType::Out
                            || arg->m_intent == ASR::intentType::InOut))) {
                    func_array_params.insert(&arg->base);
                }
            } else if (ASRUtils::is_allocatable(arg->m_type)) {
                // Allocatable out parameter (from subroutine_from_function):
                // may be backed by thread-local stack (constant size) or by
                // a device workspace buffer (runtime size).
                src << space_prefix(var_memory_space(arg->m_type))
                    << gpu_type(arg->m_type) << "* "
                    << arg->m_name;
                alloc_pointer_params.insert(&arg->base);
                // An allocatable dummy reaches the device as a bare pointer
                // too, so its extents have to travel with it just like those
                // of any other array dummy.
                if (allocatable_needs_extent_params(arg->m_type)) {
                    ASR::Array_t *aarr = ASR::down_cast<ASR::Array_t>(
                        ASRUtils::type_get_past_allocatable(arg->m_type));
                    std::string aname(arg->m_name);
                    std::string total;
                    for (size_t d = 0; d < aarr->n_dims; d++) {
                        std::string dim_name = GpuNames::dim_size(
                            aname, d);
                        src << ", " << offset_type() << " "
                            << dim_name;
                        func_array_size_params[dim_size_key(aname, d)]
                            = dim_name;
                        total += total.empty()
                            ? dim_name : (" * " + dim_name);
                    }
                    func_array_size_params[aname] = "(" + total + ")";
                }
            } else if (arg->m_intent == ASR::intentType::Out ||
                    arg->m_intent == ASR::intentType::InOut) {
                // A scalar the procedure writes is passed by reference, as
                // Fortran passes it. The actual is a variable of the
                // calling thread, such as the stop status a procedure
                // that can stop hands back (see gpu_offload_stop.h).
                src << space_prefix(ASR::memory_spaceType::Thread)
                    << gpu_type(arg->m_type) << "& " << arg->m_name;
            } else {
                src << gpu_type(arg->m_type) << " " << arg->m_name;
            }
        }
        src << ") {\n";
        indent_level++;
        // Declare the return variable if present. It is value-initialized:
        // a path that leaves it unassigned (a `stop` the function records
        // and returns from) would otherwise return an indeterminate value,
        // which lets an optimizer drop the path, the record of the stop
        // included, as the AMD GPU compiler does.
        if (fn->m_return_var) {
            ASR::Variable_t *rv = ASR::down_cast<ASR::Variable_t>(
                ASR::down_cast<ASR::Var_t>(fn->m_return_var)->m_v);
            src << get_indent() << ret_type << " " << sanitize_name(rv->m_name) << "{};\n";
        }
        // The function writes only the declarations its body refers to.
        std::vector<GpuDeclaration> declarations;
        // Declare Parameter (constant) variables from the function scope
        for (auto &item : fn->m_symtab->get_scope()) {
            if (!ASR::is_a<ASR::Variable_t>(*item.second)) continue;
            ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(
                item.second);
            if (var->m_storage != ASR::storage_typeType::Parameter) continue;
            if (!var->m_value) continue;
            declarations.push_back(variable_declaration(*var,
                [&]() { emit_named_constant_decl(var); }));
        }
        // Declare local variables (non-argument, non-return, non-parameter)
        in_inline_function = true;
        {
            // The dummies and the result, which are declared by the
            // signature rather than by a local declaration.
            std::set<ASR::symbol_t*> declared_by_signature;
            for (size_t i = 0; i < fn->n_args; i++) {
                declared_by_signature.insert(
                    ASR::down_cast<ASR::Var_t>(fn->m_args[i])->m_v);
            }
            if (fn->m_return_var) {
                declared_by_signature.insert(
                    ASR::down_cast<ASR::Var_t>(fn->m_return_var)->m_v);
            }
            for (auto &item : fn->m_symtab->get_scope()) {
                if (!ASR::is_a<ASR::Variable_t>(*item.second)) continue;
                ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(
                    item.second);
                // A named constant whose value a pass moved into an
                // assignment, as of a derived type, is declared here.
                if (var->m_storage == ASR::storage_typeType::Parameter
                        && var->m_value)
                    continue;
                if (declared_by_signature.count(item.second)) continue;
                declarations.push_back(variable_declaration(*var,
                    [&]() { emit_local_var_decl(var); }));
            }
        }
        // Pre-scan the inline function body for Allocate statements
        // and assignments from FixedSizeArray locals to allocatable
        // parameters, so we know sizes of function-internal allocatable
        // arrays (needed for array copy and broadcast assignments).
        {
            // Collect sizes of local FixedSizeArray variables
            std::map<ASR::symbol_t*, int64_t> local_fixed_sizes;
            for (auto &sym : fn->m_symtab->get_scope()) {
                if (!ASR::is_a<ASR::Variable_t>(*sym.second)) continue;
                ASR::Variable_t *var =
                    ASR::down_cast<ASR::Variable_t>(sym.second);
                ASR::ttype_t *vtype = var->m_type;
                if (!ASR::is_a<ASR::Array_t>(*vtype)) continue;
                ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(vtype);
                if (arr->m_physical_type !=
                        ASR::array_physical_typeType::FixedSizeArray)
                    continue;
                int64_t total = 1;
                bool all_const = true;
                for (size_t d = 0; d < arr->n_dims; d++) {
                    if (arr->m_dims[d].m_length &&
                            ASR::is_a<ASR::IntegerConstant_t>(
                                *arr->m_dims[d].m_length)) {
                        total *= ASR::down_cast<ASR::IntegerConstant_t>(
                            arr->m_dims[d].m_length)->m_n;
                    } else {
                        all_const = false;
                        break;
                    }
                }
                if (all_const && total > 0) {
                    local_fixed_sizes[sym.second] = total;
                }
            }
            for (size_t i = 0; i < fn->n_body; i++) {
                if (fn->m_body[i]->type == ASR::stmtType::Allocate) {
                    ASR::Allocate_t *alloc =
                        ASR::down_cast<ASR::Allocate_t>(fn->m_body[i]);
                    for (size_t ai = 0; ai < alloc->n_args; ai++) {
                        if (!alloc->m_args[ai].m_a) continue;
                        if (!ASR::is_a<ASR::Var_t>(
                                *alloc->m_args[ai].m_a))
                            continue;
                        std::string vname = ASRUtils::symbol_name(
                            ASR::down_cast<ASR::Var_t>(
                                alloc->m_args[ai].m_a)->m_v);
                        int64_t sz = compute_alloc_size(
                            alloc->m_args[ai]);
                        if (sz > 0) {
                            alloc_array_sizes[vname] = sz;
                        }
                    }
                } else if (fn->m_body[i]->type ==
                        ASR::stmtType::Assignment) {
                    ASR::Assignment_t *asgn =
                        ASR::down_cast<ASR::Assignment_t>(
                            fn->m_body[i]);
                    if (!ASR::is_a<ASR::Var_t>(*asgn->m_target)) continue;
                    ASR::expr_t *val = asgn->m_value;
                    // Unwrap ArrayPhysicalCast to reach the underlying Var
                    while (ASR::is_a<ASR::ArrayPhysicalCast_t>(*val)) {
                        val = ASR::down_cast<ASR::ArrayPhysicalCast_t>(
                            val)->m_arg;
                    }
                    std::string tgt_name = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(
                            asgn->m_target)->m_v);
                    if (ASR::is_a<ASR::StructInstanceMember_t>(*val)) {
                        ASR::StructInstanceMember_t *sm =
                            ASR::down_cast<ASR::StructInstanceMember_t>(val);
                        std::string mem_name = ASRUtils::symbol_name(
                            ASRUtils::symbol_get_past_external(sm->m_m));
                        if (ASR::is_a<ASR::Var_t>(*sm->m_v)) {
                            std::string struct_name = ASRUtils::symbol_name(
                                ASR::down_cast<ASR::Var_t>(sm->m_v)->m_v);
                            bind_component_alias(
                                struct_name + "." + mem_name, tgt_name);
                        }
                        continue;
                    }
                    if (!ASR::is_a<ASR::Var_t>(*val)) continue;
                    std::string val_name = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(val)->m_v);
                    auto fit = local_fixed_sizes.find(
                        ASR::down_cast<ASR::Var_t>(val)->m_v);
                    if (fit != local_fixed_sizes.end() &&
                            !alloc_array_sizes.count(tgt_name)) {
                        alloc_array_sizes[tgt_name] = fit->second;
                    }
                    // Propagate size info when a local pointer is
                    // assigned from a function parameter whose size
                    // is tracked (e.g. temp = assumed_shape_param).
                    auto spit = func_array_size_params.find(val_name);
                    if (spit != func_array_size_params.end() &&
                            !func_array_size_params.count(tgt_name)) {
                        func_array_size_params[tgt_name] = spit->second;
                        copy_dim_size_keys(val_name, tgt_name);
                    }
                }
            }
        }
        if (fn->m_return_var) {
            current_return_name = sanitize_name(
                ASR::down_cast<ASR::Variable_t>(
                    ASR::down_cast<ASR::Var_t>(fn->m_return_var)->m_v)
                        ->m_name);
        }
        std::string body = captured_source([&]() {
            for (size_t i = 0; i < fn->n_body; i++) {
                visit_stmt(fn->m_body[i]);
            }
        });
        src << gpu_referenced_declarations(declarations, body) << body;
        current_return_name.clear();
        in_inline_function = false;
        if (fn->m_return_var) {
            ASR::Variable_t *rv = ASR::down_cast<ASR::Variable_t>(
                ASR::down_cast<ASR::Var_t>(fn->m_return_var)->m_v);
            src << get_indent() << "return " << sanitize_name(rv->m_name) << ";\n";
        }
        indent_level--;
        src << "}\n\n";
        func_array_size_params.clear();
        func_array_lb_params.clear();
        func_array_stride_params.clear();
        func_array_data_params.clear();
        alloc_pointer_params.clear();
        func_array_params.clear();
        struct_components.clear();
        array_extent_params.clear();
        struct_from_array_elem.clear();
        current_kernel_layout = nullptr;
        current_fixed_lanes = 0;
    }

    // What `emit` writes to `src`, which it leaves as it was.
    template <typename F>
    std::string captured_source(F emit) {
        std::stringstream saved;
        saved.swap(src);
        emit();
        saved.swap(src);
        return saved.str();
    }

    // The declaration `emit` writes for `var`.
    template <typename F>
    GpuDeclaration variable_declaration(const ASR::Variable_t &var, F emit) {
        std::string name(var.m_name);
        return {{name, sanitize_name(name)}, captured_source(emit)};
    }

    void emit_kernel_signature(const ASR::Function_t &x);
    void bind_kernel_arguments(const ASR::Function_t &x);

    std::string device_function_name(const ASR::Function_t *function) const {
        const auto *type = ASRUtils::get_FunctionType(*function);
        if (type->m_deftype != ASR::deftypeType::Implementation) {
            return type->m_bindc_name ? type->m_bindc_name : function->m_name;
        }
        return std::string(function->m_name) + "_gpu_" +
            std::to_string(function->m_symtab->counter);
    }

    void visit_device_kernel(const ASR::Function_t &x) {
        GpuEmissionScope emission_scope(active_scope, x.m_symtab);
        std::string name(x.m_name);
        local_alloc_arrays.clear();
        ptr_section_sizes.clear();
        ptr_section_dim_sizes.clear();

        // Analyze blocks in the kernel body for VLAs (arrays with
        // non-constant dimensions) using the shared GPU utility.
        // This must happen before prescan_alloc_sizes so the prescan
        // can identify VLA workspace variables.
        current_vla_infos = gpu_kernel_workspaces(x);
        current_kernel_body = x.m_body;
        current_kernel_n_body = x.n_body;

        // Pre-scan Allocate statements to determine sizes
        // for local allocatable array variables.
        prescan_alloc_sizes(x);

        for (size_t i = 0; i < x.m_gpu->n_device_functions; i++) {
            auto *function = ASR::down_cast<ASR::Function_t>(
                x.m_gpu->m_device_functions[i]);
            if (ASRUtils::get_FunctionType(function)->m_deftype !=
                    ASR::deftypeType::Implementation ||
                    is_gpu_intercepted_intrinsic(function->m_name) ||
                    !emitted_funcs.insert(function).second) continue;
            emit_function_def(function, device_function_name(function));
        }

        kernel_main_loop = nullptr;
        if (dialect.overlaps_kernels()) {
            const ASR::stmt_t *first = first_memory_statement(x.m_body,
                x.n_body);
            if (first && ASR::is_a<ASR::DoLoop_t>(*first)) {
                kernel_main_loop = first;
            }
        }
        emit_kernel_signature(x);
        bind_kernel_arguments(x);

        // Declare local variables (non-argument variables in kernel scope)
        std::set<std::string> arg_names;
        for (size_t i = 0; i < x.n_args; i++) {
            arg_names.insert(ASRUtils::symbol_name(
                ASR::down_cast<ASR::Var_t>(x.m_args[i])->m_v));
        }
        for (ASR::Variable_t *var : gpu_scope_declaration_order(
                x.m_symtab, current_vla_infos, arg_names)) {
            kernel_declarations.push_back(variable_declaration(*var,
                [&]() { emit_local_var_decl(var); }));
        }

        trailing_barriers.clear();
        find_trailing_barriers(x.m_body, x.n_body);
        writing_kernel_body = true;
        std::string body = captured_source([&]() {
            for (size_t i = 0; i < x.n_body; i++) {
                visit_stmt(x.m_body[i]);
            }
        });
        writing_kernel_body = false;
        std::string code = gpu_referenced_declarations(kernel_declarations,
            body) + body;
        kernel_declarations.clear();
        std::string test = common_lanes_test(x);
        if (test.empty()) {
            src << code;
        } else {
            // The kernel twice: for the lanes most launches give it, which
            // the device compiler then knows (its loops have constant steps
            // and trip counts, its combinations stay in the warp), and for
            // any other number.
            std::string in = get_indent(), nested;
            for (size_t i = 0; i < code.size(); i++) {
                if (i == 0 || code[i - 1] == '\n') nested += "    ";
                nested += code[i];
            }
            src << in << "if (" << test << ") {\n" << nested << in
                << "} else {\n" << nested << in << "}\n";
        }

        indent_level--;
        src << "}\n\n";

        if (!kernel_variant.name.empty()) {
            std::string kernel_source = src.str().substr(
                static_cast<size_t>(kernel_variant.start));
            LCOMPILERS_ASSERT(kernel_source.rfind(kernel_variant.signature, 0)
                == 0);
            std::string body = kernel_source.substr(
                kernel_variant.signature.size());
            for (const auto &r : dialect.variant_rewrites(
                    kernel_variant.fixed_lanes)) {
                size_t at = body.find(r.first);
                LCOMPILERS_ASSERT(at != std::string::npos);
                body.replace(at, r.first.size(), r.second);
            }
            src << kernel_variant.qualifier << kernel_variant.name << "("
                << body;
            kernel_variants.push_back({name, kernel_variant.name});
        }

        dialect.emit_kernel_epilogue(src, name, kernel_params);
    }

    // The lanes every launch gives an iteration of the kernel `x`, or zero
    // when a launch decides: a kernel that reads vectors of 16 bytes on a
    // block of caps.lanes_wide threads, or one whose arrays of the
    // iteration the block shares, on all the threads of a block
    // (gpu_vector_lanes.cpp).
    int64_t kernel_fixed_lanes(const ASR::Function_t &x) const {
        if (x.m_gpu == nullptr || x.m_gpu->m_lanes == nullptr) return 0;
        if (gpu_kernel_block_shared(x)) return x.m_gpu->m_lanes_max;
        GpuDeviceCapabilities kernel_caps = gpu_device_capabilities(co.po);
        if (kernel_caps.lanes_wide > 0
                && x.m_gpu->m_lanes_max == kernel_caps.lanes_wide) {
            return kernel_caps.lanes_wide;
        }
        return 0;
    }

    // The second version of the kernel being written, for more blocks per
    // multiprocessor (emit_kernel_signature): where its source starts, the
    // start of the kernel's signature, which the second version replaces
    // by its qualifier and name. No name when there is none.
    struct KernelVariant {
        std::streampos start = 0;
        std::string signature, qualifier, name;
        // The lanes every launch gives an iteration (kernel_fixed_lanes).
        int64_t fixed_lanes = 0;
    };
    KernelVariant kernel_variant;
    // The kernels of the translation unit that have a second version, and
    // its name.
    std::vector<std::pair<std::string, std::string>> kernel_variants;

    // The test, empty for none, of the lanes a launch most often gives the
    // kernel `x`, when they are a run-time value: kernels that every
    // launch gives the same lanes name them as a constant already
    // (emit_lane_prologue).
    std::string common_lanes_test(const ASR::Function_t &x) const {
        const ASR::gpu_kernel_layout_t &layout = *x.m_gpu;
        if (layout.m_lanes == nullptr || kernel_fixed_lanes(x) > 0) {
            return "";
        }
        for (size_t i = 0; i < layout.n_scalars; i++) {
            if (layout.m_scalars[i].m_member == nullptr
                    && ASRUtils::symbol_get_past_external(
                        layout.m_scalars[i].m_variable)
                    == ASRUtils::symbol_get_past_external(layout.m_lanes)) {
                return dialect.common_lanes_test(
                    gpu_argument_name(layout.m_scalars[i], layout),
                    layout.m_lanes_max);
            }
        }
        return "";
    }

    // The lane barriers the kernel being written ends with: past them its
    // threads return, so they wait for nothing.
    std::set<const ASR::stmt_t*> trailing_barriers;
    // Whether the statements being written are those of a kernel, not of
    // a device function it calls.
    bool writing_kernel_body = false;
    void find_trailing_barriers(ASR::stmt_t **body, size_t n) {
        // A combination of array reductions reads only what the first lane
        // of each iteration holds, and waits for the others itself where it
        // has to (asr_to_cuda.cpp), so the barriers before it are as good as
        // the kernel's last.
        while (n > 0 && ASR::is_a<ASR::GpuReduceCombine_t>(*body[n - 1])) {
            n--;
        }
        while (n > 0 && ASR::is_a<ASR::GpuLaneBarrier_t>(*body[n - 1])) {
            trailing_barriers.insert(body[--n]);
        }
        if (n == 0) return;
        ASR::stmt_t *last = body[n - 1];
        if (ASR::is_a<ASR::BlockCall_t>(*last)) {
            ASR::symbol_t *b = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::BlockCall_t>(last)->m_m);
            if (ASR::is_a<ASR::Block_t>(*b)) {
                ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(b);
                find_trailing_barriers(block->m_body, block->n_body);
            }
        } else if (ASR::is_a<ASR::If_t>(*last)) {
            ASR::If_t *i = ASR::down_cast<ASR::If_t>(last);
            find_trailing_barriers(i->m_body, i->n_body);
            find_trailing_barriers(i->m_orelse, i->n_orelse);
        }
    }

    // Whether the vectors the GpuWideLoad statements in `body` read all
    // start at a multiple of 16 bytes, as a C condition; empty when the
    // body has none.
    std::string wide_loads_aligned(ASR::stmt_t **body, size_t n_body) {
        class Found : public ASR::BaseWalkVisitor<Found> {
        public:
            std::vector<const ASR::GpuWideLoad_t*> loads;
            void visit_GpuWideLoad(const ASR::GpuWideLoad_t &x) {
                loads.push_back(&x);
            }
            void visit_BlockCall(const ASR::BlockCall_t &x) {
                ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(
                    ASRUtils::symbol_get_past_external(x.m_m));
                for (size_t i = 0; i < block->n_body; i++) {
                    this->visit_stmt(*block->m_body[i]);
                }
            }
        } found;
        for (size_t i = 0; i < n_body; i++) found.visit_stmt(*body[i]);
        std::set<std::string> seen;
        std::string out;
        for (const ASR::GpuWideLoad_t *w : found.loads) {
            std::string c = dialect.wide_aligned(expr_str(w->m_array),
                w->m_aligned ? expr_str(w->m_aligned) : "true");
            if (!seen.insert(c).second) continue;
            out += (out.empty() ? "" : " && ") + c;
        }
        return out;
    }

    // Whether the iterations of a loop with these statements combine values
    // across the lanes of an iteration (GpuLaneReduce, a lane barrier)
    // outside the loops inside it, and one of those reads vectors: the
    // grid-stride loop of a kernel with a reduction, whose iterations are
    // whole iterations of the offloaded loop. Written twice for the test of
    // whether its vectors start at a multiple of 16 bytes, it would have its
    // combinations, their shared memory and their barriers twice; the loops
    // inside it that read the vectors are written twice instead (a
    // matrix-vector product took 9% longer).
    bool combines_lanes_around_loops(ASR::stmt_t **body, size_t n_body) {
        class Found : public ASR::BaseWalkVisitor<Found> {
        public:
            bool combines = false;
            bool loop_reads_vectors = false;
            void visit_GpuLaneReduce(const ASR::GpuLaneReduce_t &) {
                combines = true;
            }
            void visit_GpuLaneBarrier(const ASR::GpuLaneBarrier_t &) {
                combines = true;
            }
            void visit_DoLoop(const ASR::DoLoop_t &x) {
                loop_reads_vectors = loop_reads_vectors
                    || holds_wide_load(x.m_body, x.n_body);
            }
            void visit_WhileLoop(const ASR::WhileLoop_t &x) {
                loop_reads_vectors = loop_reads_vectors
                    || holds_wide_load(x.m_body, x.n_body);
            }
            void visit_BlockCall(const ASR::BlockCall_t &x) {
                ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(
                    ASRUtils::symbol_get_past_external(x.m_m));
                for (size_t i = 0; i < block->n_body; i++) {
                    this->visit_stmt(*block->m_body[i]);
                }
            }
        } found;
        for (size_t i = 0; i < n_body; i++) found.visit_stmt(*body[i]);
        return found.combines && found.loop_reads_vectors;
    }

    // Writes a counted loop, a `do` statement.
    void emit_do_loop(ASR::stmt_t *stmt) {
        ASR::DoLoop_t *dl = ASR::down_cast<ASR::DoLoop_t>(stmt);
        if (dl->n_orelse > 0) {
            // Only internal lowerings create a loop-else, and none
            // of them runs on device code.
            throw CodeGenError("gpu offload: a DO loop with an "
                "else block reached the device code generator",
                stmt->base.loc);
        }
        GpuLoopFrame frame = begin_loop(dl->m_name, dl->m_body,
            dl->n_body);
        std::set<ASR::symbol_t*> written = loop_written(
            dl->m_body, dl->n_body);
        if (dl->m_head.m_v != nullptr) {
            written.insert(gpu_designator_base(dl->m_head.m_v).root);
        }
        bool wide = holds_wide_load(dl->m_body, dl->n_body);
        if (!wide && predicated_unroll(*dl)) {
            emit_predicated_loop(*dl, frame, written);
            return;
        }
        // The loop over the chunks of a row is unrolled whatever the size
        // of its body: it reads vectors, and each iteration is long.
        emit_counted_for(dl->m_head, written, stmt->base.loc,
            small_innermost_loop(dl->m_body, dl->n_body) || wide,
            holds_lane_reduce(dl->m_body, dl->n_body), wide,
            indexes_registers(*dl));
        emit_loop_body(frame, dl->m_body, dl->n_body);
        if (stmt == kernel_main_loop) {
            dialect.emit_dependents_trigger(src, get_indent());
        }
    }

    // The iterations a predicated loop takes at a time (predicated_unroll).
    static constexpr int64_t predicated_unroll_factor = 8;

    // Whether the loop `l` of a kernel whose every launch gives an
    // iteration the lanes of a block (kernel_fixed_lanes) is written as
    // predicated_unroll_factor iterations at a time, each under a test of
    // the end: a short loop of a body of few statements, a step known at
    // compile time and a number of iterations that is not (the chunks of
    // an attention). nvcc unrolls such a loop by its pragma and runs the
    // iterations it has left one after another, each waiting for its load;
    // predicated, the loads of the iterations of a step are issued
    // together (the merge of 19 chunks went from 6.9 to 4.2 us on an
    // H200).
    bool predicated_unroll(const ASR::DoLoop_t &l) {
        if (current_fixed_lanes <= 0 || l.m_head.m_v == nullptr
                || dialect.unroll_whole_pragma().empty()
                || !small_innermost_loop(l.m_body, l.n_body)
                || holds_lane_reduce(l.m_body, l.n_body)) {
            return false;
        }
        int64_t step = 0, end = 0, start = 0;
        if (!ASRUtils::extract_value(ASRUtils::expr_value(
                    l.m_head.m_increment), step) || step <= 0) {
            return false;
        }
        if (ASRUtils::extract_value(ASRUtils::expr_value(l.m_head.m_start),
                    start)
                && ASRUtils::extract_value(ASRUtils::expr_value(
                    l.m_head.m_end), end)) {
            return false;
        }
        class Leaves : public ASR::BaseWalkVisitor<Leaves> {
        public:
            bool found = false;
            void visit_Exit(const ASR::Exit_t &) { found = true; }
            void visit_Cycle(const ASR::Cycle_t &) { found = true; }
            void visit_Return(const ASR::Return_t &) { found = true; }
        } leaves;
        for (size_t i = 0; i < l.n_body; i++) leaves.visit_stmt(*l.m_body[i]);
        return !leaves.found;
    }

    // Writes the loop of predicated_unroll: steps of the iterations, each
    // iteration of a step under a test of the count, unrolled whole; the
    // variable ends one step past the last iteration, as Fortran has it.
    // The iterations are counted in unsigned arithmetic, as
    // emit_counted_for counts them, so that an end near the largest value
    // of the type does not overflow.
    void emit_predicated_loop(const ASR::DoLoop_t &l,
            const GpuLoopFrame &frame,
            const std::set<ASR::symbol_t*> &written) {
        ASR::ttype_t *type = ASRUtils::expr_type(l.m_head.m_v);
        std::string type_name = gpu_type(type);
        std::string unsigned_name = ASRUtils::extract_kind_from_ttype_t(
            type) == 8 ? "unsigned long long" : "unsigned";
        std::string v = captured_source([&]() { visit_expr(l.m_head.m_v); });
        std::string start = loop_control(l.m_head.m_start, "start", type,
            written);
        std::string end = loop_control(l.m_head.m_end, "end", type, written);
        std::string inc = captured_source([&]() {
            visit_expr(l.m_head.m_increment); });
        std::string id = std::to_string(loop_control_count++);
        std::string trips = "__lfortran_trips_" + id;
        std::string base = "__lfortran_base_" + id;
        std::string k = "__lfortran_part_" + id;
        // The value of the variable `count` steps from the start.
        auto value = [&](const std::string &count) {
            return "(" + type_name + ")((" + unsigned_name + ")(" + start
                + ") + (" + unsigned_name + ")(" + count + ") * ("
                + unsigned_name + ")(" + inc + "))";
        };
        std::string in = get_indent();
        int64_t u = predicated_unroll_factor;
        src << in << "const " << type_name << " " << trips << " = " << end
            << " >= " << start << " ? (" << type_name << ")(("
            << unsigned_name << ")(" << end << " - " << start << ") / ("
            << unsigned_name << ")(" << inc << ")) + 1 : 0;\n";
        src << in << "for (" << type_name << " " << base << " = 0; " << base
            << " < " << trips << "; " << base << " += " << u << ") {\n";
        src << in << "    " << dialect.unroll_whole_pragma() << "\n";
        src << in << "    for (int " << k << " = 0; " << k << " < " << u
            << "; " << k << "++) {\n";
        src << in << "        if (" << base << " + " << k << " < " << trips
            << ") {\n";
        src << in << "            " << v << " = " << value(base + " + " + k)
            << ";\n";
        indent_level += 2;
        emit_loop_body(frame, l.m_body, l.n_body);
        indent_level -= 2;
        src << in << "    }\n" << in << "}\n";
        src << in << v << " = " << value(trips) << ";\n";
    }

    // The most iterations of a loop unrolled whole for a private array it
    // indexes (indexes_registers).
    static constexpr int64_t whole_unroll_max = 64;

    // Whether `l` runs at most whole_unroll_max iterations, known at compile
    // time, has no loop inside, and indexes an array of the thread's own by
    // its variable: the elements a lane keeps of a column
    // (gpu_vector_lanes.cpp, hold_elements). Unrolled whole, every index is
    // a constant, and the array lives in registers rather than in the
    // thread's local memory.
    static bool indexes_registers(const ASR::DoLoop_t &l) {
        if (l.m_head.m_v == nullptr) return false;
        int64_t start = 0, end = 0, step = 1;
        if (!ASRUtils::extract_value(ASRUtils::expr_value(l.m_head.m_start),
                    start)
                || !ASRUtils::extract_value(ASRUtils::expr_value(
                    l.m_head.m_end), end)
                || (l.m_head.m_increment && !ASRUtils::extract_value(
                    ASRUtils::expr_value(l.m_head.m_increment), step))
                || step <= 0 || end < start
                || (end - start)/step + 1 > whole_unroll_max
                || !small_innermost_loop(l.m_body, l.n_body)) {
            return false;
        }
        class Finder : public ASR::BaseWalkVisitor<Finder> {
        public:
            ASR::symbol_t *v;
            bool found = false;
            void visit_ArrayItem(const ASR::ArrayItem_t &x) {
                if (ASR::is_a<ASR::Var_t>(*x.m_v)) {
                    ASR::symbol_t *a = ASRUtils::symbol_get_past_external(
                        ASR::down_cast<ASR::Var_t>(x.m_v)->m_v);
                    ASR::Variable_t *var = ASR::is_a<ASR::Variable_t>(*a)
                        ? ASR::down_cast<ASR::Variable_t>(a) : nullptr;
                    // Not a named constant, which the device compiler
                    // folds already.
                    ASR::ttype_t *t = var && var->m_storage
                            == ASR::storage_typeType::Default
                            && var->m_value == nullptr
                            && var->m_symbolic_value == nullptr
                        ? var->m_type : nullptr;
                    if (t && ASR::is_a<ASR::Array_t>(*t)
                            && ASR::down_cast<ASR::Array_t>(t)->m_memory_space
                                == ASR::memory_spaceType::Thread) {
                        for (size_t i = 0; i < x.n_args; i++) {
                            ASR::expr_t *sub = x.m_args[i].m_right;
                            CountVar c(v);
                            if (sub) c.visit_expr(*sub);
                            if (c.found) found = true;
                        }
                    }
                }
                ASR::BaseWalkVisitor<Finder>::visit_ArrayItem(x);
            }
            class CountVar : public ASR::BaseWalkVisitor<CountVar> {
            public:
                ASR::symbol_t *v;
                bool found = false;
                explicit CountVar(ASR::symbol_t *v_) : v(v_) {}
                void visit_Var(const ASR::Var_t &x) {
                    if (ASRUtils::symbol_get_past_external(x.m_v) == v) {
                        found = true;
                    }
                }
            };
        } finder;
        finder.v = gpu_designator_base(l.m_head.m_v).root;
        for (size_t i = 0; i < l.n_body && !finder.found; i++) {
            finder.visit_stmt(*l.m_body[i]);
        }
        return finder.found;
    }

    bool wide_versioned = false;
    bool wide_assume_aligned = false;

    // Opens a loop: one that an exit or a cycle of its own leaves from a
    // loop inside it gets the variable that says which one did.
    GpuLoopFrame begin_loop(const char *name, ASR::stmt_t **body,
            size_t n_body) {
        GpuLoopFrame frame{name, ""};
        if (name != nullptr) {
            GpuLeavesThroughLoop leaves(name);
            for (size_t i = 0; i < n_body; i++) {
                leaves.visit_stmt(*body[i]);
            }
            if (leaves.found) {
                frame.leave = "__lfortran_leave_"
                    + std::to_string(leave_count++);
                src << get_indent() << "int " << frame.leave << " = 0;\n";
            }
        }
        return frame;
    }

    // Writes the body of a loop whose header is written, and closes it.
    // An exit or a cycle of an enclosing loop that broke out of it goes
    // on to that loop.
    void emit_loop_body(const GpuLoopFrame &frame, ASR::stmt_t **body,
            size_t n_body) {
        emit_loop_body(frame, [&]() {
            for (size_t i = 0; i < n_body; i++) {
                visit_stmt(body[i]);
            }
        });
    }

    template <typename F>
    void emit_loop_body(const GpuLoopFrame &frame, F emit_body) {
        indent_level++;
        loop_frames.push_back(frame);
        emit_body();
        loop_frames.pop_back();
        indent_level--;
        src << get_indent() << "}\n";
        for (size_t f = 0; f < loop_frames.size(); f++) {
            const std::string &leave = loop_frames[f].leave;
            if (leave.empty()) continue;
            if (f + 1 < loop_frames.size()) {
                src << get_indent() << "if (" << leave << " != 0) break;\n";
            } else {
                src << get_indent() << "if (" << leave << " == 1) break;\n";
                src << get_indent() << "if (" << leave << " == 2) {\n";
                src << get_indent() << "    " << leave << " = 0;\n";
                src << get_indent() << "    continue;\n";
                src << get_indent() << "}\n";
            }
        }
    }

    // Everything the statements of a loop body can modify (see
    // GpuWrittenRootCollector), and the indices of the DO CONCURRENT
    // loops among them.
    static std::set<ASR::symbol_t*> loop_written(ASR::stmt_t **body,
            size_t n_body) {
        struct ConcurrentIndices : public ASRUtils::BlockBodyWalkVisitor<
                ConcurrentIndices> {
            std::set<ASR::symbol_t*> indices;
            void visit_DoConcurrentLoop(const ASR::DoConcurrentLoop_t &x) {
                for (size_t i = 0; i < x.n_head; i++) {
                    indices.insert(gpu_designator_base(x.m_head[i].m_v).root);
                }
                ASRUtils::BlockBodyWalkVisitor<ConcurrentIndices>
                    ::visit_DoConcurrentLoop(x);
            }
        };
        GpuWrittenRootCollector collector;
        ConcurrentIndices concurrent;
        for (size_t i = 0; i < n_body; i++) {
            collector.visit_stmt(*body[i]);
            concurrent.visit_stmt(*body[i]);
        }
        std::set<ASR::symbol_t*> written = collector.roots;
        written.insert(concurrent.indices.begin(), concurrent.indices.end());
        return written;
    }

    // Opens the nested `for` loops of the indices of a DO CONCURRENT from
    // the `h`-th on, the first index outermost, and writes its body in the
    // innermost. Device code runs its iterations in order.
    void emit_concurrent_loops(const ASR::DoConcurrentLoop_t &x, size_t h,
            const std::set<ASR::symbol_t*> &written, const Location &loc) {
        GpuLoopFrame frame{nullptr, ""};
        emit_counted_for(x.m_head[h], written, loc);
        if (h + 1 == x.n_head) {
            emit_loop_body(frame, x.m_body, x.n_body);
        } else {
            emit_loop_body(frame, [&]() {
                emit_concurrent_loops(x, h + 1, written, loc);
            });
        }
    }

    size_t loop_control_count = 0;

    // Whether the kernel being written streams down rows of a matrix
    // (streams_strided_rows).
    bool kernel_streams_strided_rows = false;
    // Whether the kernel has lanes that read vectors of 16 bytes.
    bool kernel_lane_vectors = false;
    // Numbers the shared arrays of batched lane combinations (emit_stmts).
    int batched_reductions = 0;

    // Whether the kernel being written runs each iteration on lanes.
    bool kernel_has_lanes() const {
        return current_kernel_layout != nullptr
            && current_kernel_layout->m_lanes != nullptr;
    }

    // Whether the vector `w` reads is one of a matrix (an array of two or
    // more dimensions) that the kernel does not write, read where the lanes
    // of an iteration share a loop: a row of the weights of a matrix-vector
    // product. Such vectors are read in the order of the statements
    // (dialect.wide_load), all at the start of a step of the loop.
    bool wide_load_pinned(const ASR::GpuWideLoad_t &w) const {
        if (!kernel_has_lanes()
                || !ASR::is_a<ASR::ArrayItem_t>(*w.m_source)
                || ASR::down_cast<ASR::ArrayItem_t>(w.m_source)->n_args < 2
                || !ASR::is_a<ASR::Var_t>(*w.m_array)) {
            return false;
        }
        ASR::symbol_t *array = ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::Var_t>(w.m_array)->m_v);
        for (size_t i = 0; i < current_kernel_layout->n_buffers; i++) {
            const ASR::gpu_kernel_argument_t &a =
                current_kernel_layout->m_buffers[i];
            if (a.m_member == nullptr && a.m_kind
                        == ASR::gpu_argument_kindType::GpuArray
                    && ASRUtils::symbol_get_past_external(a.m_variable)
                        == array) {
                return !a.m_written;
            }
        }
        return false;
    }

    // Whether a launch may give an iteration of the kernel being written
    // the lanes of a whole block, more than a SIMD-group has.
    bool kernel_has_block_lanes() const {
        return kernel_has_lanes() && current_kernel_layout->m_lanes_max > 32;
    }

    // Whether a sequential loop with this body is unrolled
    // (dialect.unroll_pragma): one of at most 8 statements with no loop in
    // it, such as the inner product of a matrix-vector product. Unrolled,
    // a thread has the loads of several iterations in flight at once,
    // which a GPU needs to keep its memory busy with few threads.
    static bool small_innermost_loop(ASR::stmt_t **body, size_t n_body) {
        class HasLoop : public ASR::BaseWalkVisitor<HasLoop> {
        public:
            bool found = false;
            void visit_DoLoop(const ASR::DoLoop_t &) { found = true; }
            void visit_WhileLoop(const ASR::WhileLoop_t &) { found = true; }
            void visit_DoConcurrentLoop(const ASR::DoConcurrentLoop_t &) {
                found = true;
            }
            void visit_BlockCall(const ASR::BlockCall_t &) { found = true; }
        };
        if (n_body == 0 || n_body > 8) return false;
        HasLoop h;
        for (size_t i = 0; i < n_body && !h.found; i++) h.visit_stmt(*body[i]);
        return !h.found;
    }

    // Whether the statements combine the values of the lanes of an
    // iteration (GpuLaneReduce).
    // Whether a loop reads vectors of 16 bytes per iteration
    // (gpu_wide_loads.cpp): then each iteration holds the loads of 16
    // elements and their arithmetic already, and the loop is unrolled less.
    static bool holds_wide_load(ASR::stmt_t **body, size_t n_body) {
        class Found : public ASR::BaseWalkVisitor<Found> {
        public:
            bool found = false;
            std::set<const ASR::Function_t*> seen;
            void visit_GpuWideLoad(const ASR::GpuWideLoad_t &) {
                found = true;
            }
            // A function the loop calls holds the loads as well.
            void visit_FunctionCall(const ASR::FunctionCall_t &x) {
                ASR::symbol_t *callee =
                    ASRUtils::symbol_get_past_external(x.m_name);
                if (ASR::is_a<ASR::Function_t>(*callee)) {
                    ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(callee);
                    if (seen.insert(f).second) {
                        for (size_t i = 0; i < f->n_body && !found; i++) {
                            this->visit_stmt(*f->m_body[i]);
                        }
                    }
                }
                ASR::BaseWalkVisitor<Found>::visit_FunctionCall(x);
            }
            void visit_BlockCall(const ASR::BlockCall_t &x) {
                ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(
                    ASRUtils::symbol_get_past_external(x.m_m));
                for (size_t i = 0; i < block->n_body; i++) {
                    this->visit_stmt(*block->m_body[i]);
                }
            }
        };
        Found f;
        for (size_t i = 0; i < n_body && !f.found; i++) f.visit_stmt(*body[i]);
        return f.found;
    }

    static bool holds_lane_reduce(ASR::stmt_t **body, size_t n_body) {
        class Found : public ASR::BaseWalkVisitor<Found> {
        public:
            bool found = false;
            void visit_GpuLaneReduce(const ASR::GpuLaneReduce_t &) {
                found = true;
            }
            void visit_BlockCall(const ASR::BlockCall_t &x) {
                ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(
                    ASRUtils::symbol_get_past_external(x.m_m));
                for (size_t i = 0; i < block->n_body; i++) {
                    this->visit_stmt(*block->m_body[i]);
                }
            }
        };
        Found f;
        for (size_t i = 0; i < n_body && !f.found; i++) f.visit_stmt(*body[i]);
        return f.found;
    }

    // Whether `kernel` has a small innermost loop (small_innermost_loop)
    // that reads an array through its variable times a stride that is not
    // a constant: each thread then streams down a row of a matrix that the
    // threads of the launch read a column of together (`a(i, j)` over `j`,
    // laid out as `(i - lb1) + n*(j - lb2)`). Such a thread needs the loads
    // of the unrolled iterations in flight at once, and the registers for
    // them, rather than many other threads to hide each load.
    static bool streams_strided_rows(const ASR::Function_t &kernel) {
        class Rows : public ASR::BaseWalkVisitor<Rows> {
        public:
            bool found = false;
            ASR::symbol_t *v = nullptr;
            static bool mentions(ASR::expr_t *e, ASR::symbol_t *s) {
                class M : public ASR::BaseWalkVisitor<M> {
                public:
                    ASR::symbol_t *s; bool found = false;
                    void visit_Var(const ASR::Var_t &x) {
                        if (ASRUtils::symbol_get_past_external(x.m_v) == s) {
                            found = true;
                        }
                    }
                } m;
                m.s = s;
                m.visit_expr(*e);
                return m.found;
            }
            void visit_IntegerBinOp(const ASR::IntegerBinOp_t &x) {
                if (v != nullptr && x.m_op == ASR::binopType::Mul) {
                    bool l = mentions(x.m_left, v), r = mentions(x.m_right, v);
                    if ((l && !r && !ASRUtils::expr_value(x.m_right))
                            || (r && !l && !ASRUtils::expr_value(x.m_left))) {
                        found = true;
                    }
                }
                ASR::BaseWalkVisitor<Rows>::visit_IntegerBinOp(x);
            }
            void visit_ArrayItem(const ASR::ArrayItem_t &x) {
                // A later subscript of an array not yet laid out flat.
                for (size_t i = 1; v != nullptr && i < x.n_args; i++) {
                    if (x.m_args[i].m_right && mentions(x.m_args[i].m_right, v)
                            && !(x.m_args[0].m_right
                                && mentions(x.m_args[0].m_right, v))) {
                        found = true;
                    }
                }
                ASR::BaseWalkVisitor<Rows>::visit_ArrayItem(x);
            }
            void visit_DoLoop(const ASR::DoLoop_t &x) {
                if (small_innermost_loop(x.m_body, x.n_body)
                        && x.m_head.m_v != nullptr
                        && ASR::is_a<ASR::Var_t>(*x.m_head.m_v)) {
                    ASR::symbol_t *saved = v;
                    v = ASRUtils::symbol_get_past_external(
                        ASR::down_cast<ASR::Var_t>(x.m_head.m_v)->m_v);
                    for (size_t i = 0; i < x.n_body; i++) {
                        this->visit_stmt(*x.m_body[i]);
                    }
                    v = saved;
                    return;
                }
                ASR::BaseWalkVisitor<Rows>::visit_DoLoop(x);
            }
            void visit_BlockCall(const ASR::BlockCall_t &x) {
                ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(
                    ASRUtils::symbol_get_past_external(x.m_m));
                for (size_t i = 0; i < block->n_body; i++) {
                    this->visit_stmt(*block->m_body[i]);
                }
            }
        } rows;
        for (size_t i = 0; i < kernel.n_body && !rows.found; i++) {
            rows.visit_stmt(*kernel.m_body[i]);
        }
        return rows.found;
    }

    // The scalars of the kernel being written that are positive by
    // construction: the lanes of an iteration.
    std::set<ASR::symbol_t*> positive_scalars() const {
        std::set<ASR::symbol_t*> positive;
        if (current_kernel_layout != nullptr
                && current_kernel_layout->m_lanes != nullptr) {
            positive.insert(ASRUtils::symbol_get_past_external(
                current_kernel_layout->m_lanes));
        }
        return positive;
    }

    // The end or the step of a counted loop as its `for` header writes
    // it. Fortran evaluates both once, before the loop: one that the loop
    // cannot change is written as it is, anything else is copied into a
    // constant first.
    std::string loop_control(ASR::expr_t *e, const char *role,
            ASR::ttype_t *type, const std::set<ASR::symbol_t*> &written) {
        std::set<ASR::symbol_t*> private_scalars;
        if (current_kernel_layout != nullptr) {
            // A kernel reads its scalar arguments into locals of its own.
            for (size_t i = 0; i < current_kernel_layout->n_scalars; i++) {
                const ASR::gpu_kernel_argument_t &a =
                    current_kernel_layout->m_scalars[i];
                if (a.m_member == nullptr) {
                    private_scalars.insert(
                        ASRUtils::symbol_get_past_external(a.m_variable));
                }
            }
        }
        if (CUtils::loop_control_invariant(e, written, private_scalars)) {
            return captured_source([&]() { visit_expr(e); });
        }
        std::string name = std::string("__lfortran_") + role + "_"
            + std::to_string(loop_control_count++);
        src << get_indent() << "const " << gpu_type(type) << " " << name
            << " = ";
        visit_expr(e);
        src << ";\n";
        return name;
    }

    // Opens the C `for` of the counted loop `head`, whose body modifies
    // `written`, its own index included. The loop tests `<=` for a
    // positive step and `>=` for a negative one, so it ends with the index
    // one step past the last iteration, and a loop that runs no iteration
    // leaves it at the start, as Fortran has it. Only a step whose sign is
    // not evident (see CUtils::loop_step_sign) needs a test that depends
    // on it.
    void emit_counted_for(const ASR::do_loop_head_t &head,
            const std::set<ASR::symbol_t*> &written, const Location &loc,
            bool unroll = false, bool unroll_few = false,
            bool wide = false, bool whole = false) {
        if (head.m_v == nullptr) {
            src << get_indent() << "for (;;) {\n";
            return;
        }
        LCOMPILERS_ASSERT(head.m_start != nullptr && head.m_end != nullptr
            && head.m_increment != nullptr);
        ASR::ttype_t *type = ASRUtils::expr_type(head.m_v);
        int64_t step = 0;
        bool step_known = ASRUtils::extract_value(
            ASRUtils::expr_value(head.m_increment), step);
        if (step_known && step == 0) {
            throw CodeGenError("gpu offload: a DO loop with a zero step "
                "reached the device code generator", loc);
        }
        std::string end = loop_control(head.m_end, "end", type, written);
        std::string inc = step_known ? std::string()
            : loop_control(head.m_increment, "step", type, written);
        std::string v = captured_source([&]() { visit_expr(head.m_v); });
        int sign = step_known ? (step > 0 ? 1 : -1)
            : CUtils::loop_step_sign(head.m_increment, positive_scalars());
        bool pragma = unroll && !dialect.unroll_pragma().empty();
        // The loops the compiler made of a grid-stride reduction keep the
        // short unroll: they run few iterations, and a deep one only costs
        // registers.
        bool deep = kernel_streams_strided_rows && v.rfind("__gpu_", 0) != 0;
        if (pragma && !step_known && sign > 0) {
            // A loop whose step is a run-time value, as the loop of one lane
            // of an iteration is (gpu_vector_lanes.cpp), is counted by the
            // number of its iterations: nvcc unrolls this form, but not
            // `for (i = start + lane; i <= end; i += lanes)`, whose
            // iterations it cannot count ahead. A column sum over
            // 12,288 rows reads 3.7 TB/s on an H200 in the second form and
            // 4.4 TB/s in the first. The index still ends one step past the
            // last iteration.
            std::string trips = "__lfortran_trips_"
                + std::to_string(loop_control_count);
            std::string count = "__lfortran_count_"
                + std::to_string(loop_control_count++);
            std::string type_name = gpu_type(type);
            src << get_indent() << v << " = ";
            visit_expr(head.m_start);
            src << ";\n";
            // The span is not negative there, and an unsigned division is
            // shorter than a signed one.
            std::string unsigned_name = ASRUtils::extract_kind_from_ttype_t(
                type) == 8 ? "unsigned long long" : "unsigned";
            src << get_indent() << "const " << type_name << " " << trips
                << " = " << end << " >= " << v << " ? (" << type_name << ")(("
                << unsigned_name << ")(" << end << " - " << v << ") / ("
                << unsigned_name << ")(" << inc << ")) + 1 : 0;\n";
            // A loop of a constant length shared by a warp's lanes runs
            // few iterations on each (4 of 128): unrolled by 16, nvcc runs
            // them all in the loop that finishes the unrolled one, where
            // each waits for its load before the next is issued (the sums
            // over the 128 x 128 state of a gated delta rule took 3 of
            // their 4 us). It is unrolled by the iterations of a lane.
            std::string unroll_text = wide
                ? dialect.unroll_wide_pragma(kernel_lane_vectors)
                : dialect.unroll_pragma(deep);
            int64_t end_value = 0;
            if (!wide && !unroll_text.empty() && kernel_has_lanes()
                    && ASRUtils::extract_value(ASRUtils::expr_value(
                        head.m_end), end_value) && end_value > 0) {
                // The lanes of a warp, or of a kernel whose every launch
                // gives an iteration the same number.
                int64_t lanes = current_fixed_lanes > 0
                    ? current_fixed_lanes : 32;
                int64_t per_lane = (end_value + lanes - 1) / lanes;
                if (per_lane < 16) {
                    unroll_text = "#pragma unroll "
                        + std::to_string(std::max<int64_t>(per_lane, 1));
                }
            }
            src << get_indent() << unroll_text << "\n";
            src << get_indent() << "for (" << type_name << " " << count
                << " = 0; " << count << " < " << trips << "; " << count
                << "++, " << v << " += " << inc << ") {\n";
            return;
        }
        if (whole && !dialect.unroll_whole_pragma().empty()) {
            src << get_indent() << dialect.unroll_whole_pragma() << "\n";
        } else if (pragma) {
            src << get_indent() << (wide ? dialect.unroll_wide_pragma(kernel_lane_vectors)
                : dialect.unroll_pragma(deep)) << "\n";
        } else if (unroll_few && !dialect.unroll_few_pragma().empty()) {
            src << get_indent() << dialect.unroll_few_pragma() << "\n";
        }
        src << get_indent() << "for (" << v << " = ";
        visit_expr(head.m_start);
        src << "; ";
        if (sign != 0) {
            src << v << (sign > 0 ? " <= " : " >= ") << end;
        } else {
            src << inc << " > 0 ? " << v << " <= " << end << " : " << v
                << " >= " << end;
        }
        src << "; " << v;
        if (!step_known) {
            src << " += " << inc;
        } else if (step == 1) {
            src << "++";
        } else if (step == -1) {
            src << "--";
        } else if (step > 0) {
            src << " += " << step;
        } else {
            src << " -= " << -step;
        }
        src << ") {\n";
    }

    // The identity of the operation `op` of a GpuReduceCombine (0 adds, 1
    // multiplies, 2 takes the smaller, 3 the larger) in `type`: what a
    // thread that contributes nothing hands over. The extremes are the
    // largest finite values, as a reduction of a scalar starts from
    // (gpu_reduction_identity).
    std::string reduce_identity(ASR::ttype_t *type, int op) {
        int kind = ASRUtils::extract_kind_from_ttype_t(type);
        std::string t = gpu_type(type);
        if (ASRUtils::is_real(*type)) {
            double huge = kind == 8 ? 1.7976931348623157e308 : 3.40282347e38;
            double value = op == 0 ? 0.0 : op == 1 ? 1.0
                : op == 2 ? huge : -huge;
            return "((" + t + ")" + dialect.real_literal(value, kind) + ")";
        }
        std::string largest = kind == 8 ? "9223372036854775807LL"
            : "2147483647";
        std::string value = op == 0 ? "0" : op == 1 ? "1"
            : op == 2 ? largest : "(-" + largest + " - 1)";
        return "((" + t + ")" + value + ")";
    }

    // GpuReduceCombine, which the dialect writes out: it knows how the
    // threads of a block can combine values and wait for each other.
    void emit_reduce_combine(const ASR::GpuReduceCombine_t &x) {
        std::vector<GpuReduceCombineItem> items;
        for (size_t i = 0; i < x.n_items; i++) {
            const ASR::gpu_reduce_item_t &item = x.m_items[i];
            ASR::ttype_t *type = ASRUtils::expr_type(item.m_target);
            GpuReduceCombineItem code;
            code.op = item.m_op == ASR::reduction_opType::ReduceAdd ? 0
                : item.m_op == ASR::reduction_opType::ReduceMul ? 1
                : item.m_op == ASR::reduction_opType::ReduceMIN ? 2 : 3;
            code.target = expr_str(item.m_target);
            code.value = expr_str(item.m_value);
            code.type = gpu_type(type);
            code.identity = reduce_identity(type, code.op);
            code.atomic = gpu_reduce_item_atomic(item);
            // The constant the host no longer assigns before the loop, in
            // the launch's first chunk.
            if (item.m_initial != nullptr) {
                code.start = x.m_first == nullptr ? expr_str(item.m_initial)
                    : "(" + expr_str(x.m_first) + " != 0 ? "
                        + expr_str(item.m_initial) + " : " + code.target
                        + ")";
            }
            items.push_back(code);
        }
        dialect.emit_reduce_combine(src, get_indent(), items,
            expr_str(x.m_threads),
            x.m_scratch == nullptr ? std::string() : expr_str(x.m_scratch),
            kernel_has_lanes());
    }

    // `v = GpuLaneReduce(v)`: the variable and the operation (0 adds, 1
    // multiplies, 2 takes the smallest, 3 the largest).
    static bool lane_reduce_assignment(ASR::stmt_t *stmt, ASR::expr_t *&var,
            int &op) {
        if (!ASR::is_a<ASR::Assignment_t>(*stmt)) return false;
        ASR::Assignment_t *a = ASR::down_cast<ASR::Assignment_t>(stmt);
        if (!ASR::is_a<ASR::Var_t>(*a->m_target)
                || !ASR::is_a<ASR::GpuLaneReduce_t>(*a->m_value)) {
            return false;
        }
        ASR::GpuLaneReduce_t *r = ASR::down_cast<ASR::GpuLaneReduce_t>(
            a->m_value);
        if (r->m_width > 0 || !ASR::is_a<ASR::Var_t>(*r->m_arg)
                || ASR::down_cast<ASR::Var_t>(r->m_arg)->m_v
                    != ASR::down_cast<ASR::Var_t>(a->m_target)->m_v) {
            return false;
        }
        ASR::ttype_t *t = ASRUtils::expr_type(a->m_target);
        if (!ASRUtils::is_real(*t) && !ASRUtils::is_integer(*t)) return false;
        var = a->m_target;
        op = r->m_op == ASR::reduction_opType::ReduceAdd ? 0
            : r->m_op == ASR::reduction_opType::ReduceMul ? 1
            : r->m_op == ASR::reduction_opType::ReduceMIN ? 2 : 3;
        return true;
    }

    // The statements of a body. Where an iteration may have the lanes of a
    // whole block, consecutive combinations of what the lanes hold (the
    // sums of the rows of a matrix-vector product) meet in shared memory
    // together, behind one barrier rather than one each: a block of 64
    // threads that sums 4 rows of 5120 columns spent a third of its time
    // waiting at the barriers of 5 combinations.
    void emit_stmts(ASR::stmt_t **body, size_t n) {
        for (size_t i = 0; i < n; i++) {
            std::vector<std::pair<ASR::expr_t*, int>> run;
            if (kernel_has_block_lanes() && dialect.batched_block_reduce()) {
                for (size_t j = i; j < n; j++) {
                    ASR::expr_t *var = nullptr;
                    int op = 0;
                    if (!lane_reduce_assignment(body[j], var, op)) break;
                    run.push_back({var, op});
                }
            }
            // A kernel whose every launch gives an iteration the lanes of a
            // block (kernel_fixed_lanes) combines one value this way too,
            // inline, behind one barrier, rather than in
            // __lfortran_block_reduce, which waits at two.
            if (run.size() < (current_fixed_lanes > 32 ? 1u : 2u)) {
                visit_stmt(body[i]);
                continue;
            }
            std::vector<std::string> names, types;
            for (auto &r : run) {
                names.push_back(expr_str(r.first));
                types.push_back(gpu_type(ASRUtils::expr_type(r.first)));
            }
            std::string id = std::to_string(batched_reductions++);
            std::string in = get_indent();
            src << in << "if (__gpu_lanes_n > 32) {\n";
            for (size_t k = 0; k < run.size(); k++) {
                src << in << "    " << names[k] << " = __lfortran_lane_reduce<"
                    << run[k].second << ">(" << names[k]
                    << ", 32, 0xffffffffu);\n";
            }
            for (size_t k = 0; k < run.size(); k++) {
                src << in << "    __shared__ " << types[k]
                    << " __lfortran_partial" << id << "_" << k << "[32];\n";
            }
            src << in << "    if ((threadIdx.x & 31u) == 0) {\n";
            for (size_t k = 0; k < run.size(); k++) {
                src << in << "        __lfortran_partial" << id << "_" << k
                    << "[threadIdx.x >> 5] = " << names[k] << ";\n";
            }
            src << in << "    }\n" << in << "    __syncthreads();\n";
            for (size_t k = 0; k < run.size(); k++) {
                src << in << "    " << names[k] << " = __lfortran_partial" << id
                    << "_" << k << "[0];\n";
            }
            src << in << "    for (int __i = 1; __i < (__gpu_lanes_n >> 5); __i++) {\n";
            for (size_t k = 0; k < run.size(); k++) {
                src << in << "        " << names[k] << " = __lfortran_lane_combine<"
                    << run[k].second << ">(" << names[k] << ", __lfortran_partial"
                    << id << "_" << k << "[__i]);\n";
            }
            // The partial results are this combination's own: only when
            // it runs again, in a loop, must the block first have read them.
            src << in << "    }\n"
                << (writing_kernel_body && loop_frames.empty() ? ""
                    : in + "    __syncthreads();\n")
                << in << "} else {\n";
            for (size_t k = 0; k < run.size(); k++) {
                src << in << "    " << names[k] << " = __lfortran_lane_reduce<"
                    << run[k].second << ">(" << names[k]
                    << ", __gpu_lanes_n, __gpu_lane_mask);\n";
            }
            src << in << "}\n";
            i += run.size() - 1;
        }
    }

    /*
    When a kernel lets the next one start (--gpu-overlap).

    The runtime launches every kernel to overlap the kernel before it in the
    stream (programmatic stream serialization), and each kernel waits for
    the one before it (griddepcontrol.wait) at entry, before it touches
    memory, so where a kernel lets the next one start decides only how soon
    the next one is resident, never what it reads. A kernel whose first
    statement that touches memory is a loop, its main loop (the rows of a
    matrix-vector product), lets the next one start right after that loop
    (griddepcontrol.launch_dependents): the next kernel's blocks are then
    on the multiprocessors when this one ends. Letting it start right after
    the wait instead is slower: its blocks occupy the multiprocessors while
    this one still has blocks to start.
    */
    // The main loop of the kernel being written, or nullptr.
    const ASR::stmt_t *kernel_main_loop = nullptr;

    // Whether running a statement may touch memory: anything but assigning
    // scalars of the kernel, sizes of its arrays (arguments of the kernel
    // too) and constants, and tests of them.
    class TouchesMemory : public ASR::BaseWalkVisitor<TouchesMemory> {
    public:
        bool found = false;
        void visit_ArrayItem(const ASR::ArrayItem_t &) { found = true; }
        void visit_ArraySection(const ASR::ArraySection_t &) { found = true; }
        void visit_StructInstanceMember(const ASR::StructInstanceMember_t &) {
            found = true;
        }
        void visit_FunctionCall(const ASR::FunctionCall_t &) { found = true; }
        void visit_GpuLaneReduce(const ASR::GpuLaneReduce_t &) {
            found = true;
        }
        void visit_GpuLaneBroadcast(const ASR::GpuLaneBroadcast_t &) {
            found = true;
        }
        void visit_GpuAtomicFetchAdd(const ASR::GpuAtomicFetchAdd_t &) {
            found = true;
        }
        void visit_stmt(const ASR::stmt_t &x) {
            switch (x.type) {
                case ASR::stmtType::Assignment: {
                    auto *a = ASR::down_cast<ASR::Assignment_t>(&x);
                    if (!ASR::is_a<ASR::Var_t>(*a->m_target)
                            || ASRUtils::is_array(ASRUtils::expr_type(
                                a->m_target))
                            || a->m_overloaded) {
                        found = true;
                        return;
                    }
                    this->visit_expr(*a->m_value);
                    return;
                }
                case ASR::stmtType::If:
                case ASR::stmtType::Return:
                    ASR::BaseWalkVisitor<TouchesMemory>::visit_stmt(x);
                    return;
                default:
                    found = true;
                    return;
            }
        }
    };

    static bool touches_memory(const ASR::stmt_t &s) {
        TouchesMemory t;
        t.visit_stmt(s);
        return t.found;
    }

    // The first statement of `body`, or of the blocks it runs, that may
    // touch memory; nullptr when none does.
    static const ASR::stmt_t *first_memory_statement(ASR::stmt_t **body,
            size_t n) {
        for (size_t i = 0; i < n; i++) {
            if (ASR::is_a<ASR::BlockCall_t>(*body[i])) {
                ASR::symbol_t *b = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::BlockCall_t>(body[i])->m_m);
                if (!ASR::is_a<ASR::Block_t>(*b)) return body[i];
                ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(b);
                const ASR::stmt_t *s = first_memory_statement(block->m_body,
                    block->n_body);
                if (s) return s;
                continue;
            }
            if (touches_memory(*body[i])) return body[i];
        }
        return nullptr;
    }

    void visit_stmt(ASR::stmt_t *stmt) {
        switch (stmt->type) {
            case ASR::stmtType::Assignment: {
                ASR::Assignment_t *a = ASR::down_cast<ASR::Assignment_t>(stmt);
                // Track struct-from-array-element assignments for
                // correct data pointer offsetting in function calls.
                // Pattern: local_struct = arr(i) where arr is array-of-struct
                if (ASR::is_a<ASR::Var_t>(*a->m_target) &&
                        ASR::is_a<ASR::ArrayItem_t>(*a->m_value)) {
                    ASR::ArrayItem_t *ai =
                        ASR::down_cast<ASR::ArrayItem_t>(a->m_value);
                    if (ASR::is_a<ASR::Var_t>(*ai->m_v)) {
                        std::string arr_name = ASRUtils::symbol_name(
                            ASR::down_cast<ASR::Var_t>(ai->m_v)->m_v);
                        std::string tgt_name = ASRUtils::symbol_name(
                            ASR::down_cast<ASR::Var_t>(
                                a->m_target)->m_v);
                        ASR::ttype_t *arr_type =
                            ASRUtils::expr_type(ai->m_v);
                        if (is_struct_type(arr_type) &&
                                is_array_type(arr_type)) {
                            // The 0-based column-major position of the
                            // element, which is what the flattened
                            // component buffers are indexed by.
                            std::string idx_str =
                                struct_array_element_index_str(ai);
                            if (idx_str.empty()) {
                                throw CodeGenError("gpu offload: the element"
                                    " of `" + arr_name + "` assigned here "
                                    "cannot be addressed inside a gpu "
                                    "kernel", ai->base.base.loc);
                            }
                            struct_from_array_elem[tgt_name] =
                                {arr_name, idx_str};
                        }
                    }
                }
                // A copy of a derived-type value made for a call (see
                // gpu_memory_space.cpp) hands the routine the buffers of
                // the allocatable components of the original.
                if (ASR::is_a<ASR::Var_t>(*a->m_target) &&
                        ASR::is_a<ASR::Var_t>(*a->m_value) &&
                        is_struct_type(ASRUtils::expr_type(a->m_target)) &&
                        !is_array_type(ASRUtils::expr_type(a->m_target))) {
                    std::string from = std::string(ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(a->m_value)->m_v)) + ".";
                    std::string to = std::string(ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(a->m_target)->m_v)) + ".";
                    for (auto *table : {&func_array_data_params,
                            &func_array_size_params, &func_array_lb_params}) {
                        std::vector<std::pair<std::string, std::string>>
                            copies;
                        for (auto &entry : *table) {
                            // A target with components of its own keeps
                            // them: the assignment copies into them.
                            if (entry.first.compare(0, from.size(), from)
                                    == 0 && !table->count(to
                                        + entry.first.substr(from.size()))) {
                                copies.push_back({to + entry.first.substr(
                                    from.size()), entry.second});
                            }
                        }
                        for (auto &c : copies) (*table)[c.first] = c.second;
                    }
                }

                // Track pointer aliases: when a local pointer is
                // assigned from a variable whose array size is known
                // (e.g. temp = assumed_shape_param), propagate size
                // info so that later emit_array_size_expr and
                // ArrayBound lookups succeed.
                if (ASR::is_a<ASR::Var_t>(*a->m_target)) {
                    ASR::expr_t *val = a->m_value;
                    while (ASR::is_a<ASR::ArrayPhysicalCast_t>(*val)) {
                        val = ASR::down_cast<ASR::ArrayPhysicalCast_t>(
                            val)->m_arg;
                    }
                    std::string tgt_name = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(
                            a->m_target)->m_v);
                    if (ASR::is_a<ASR::StructInstanceMember_t>(*val)) {
                        ASR::StructInstanceMember_t *sm =
                            ASR::down_cast<ASR::StructInstanceMember_t>(
                                val);
                        std::string mem_name = ASRUtils::symbol_name(
                            ASRUtils::symbol_get_past_external(
                                sm->m_m));
                        if (ASR::is_a<ASR::Var_t>(*sm->m_v)) {
                            std::string struct_name =
                                ASRUtils::symbol_name(
                                    ASR::down_cast<ASR::Var_t>(
                                        sm->m_v)->m_v);
                            bind_component_alias(
                                struct_name + "." + mem_name, tgt_name);
                        }
                    } else if (ASR::is_a<ASR::Var_t>(*val)) {
                        std::string val_name = ASRUtils::symbol_name(
                            ASR::down_cast<ASR::Var_t>(val)->m_v);
                        if (!func_array_size_params.count(tgt_name)) {
                            auto spit =
                                func_array_size_params.find(val_name);
                            if (spit != func_array_size_params.end()) {
                                func_array_size_params[tgt_name]
                                    = spit->second;
                                copy_dim_size_keys(val_name, tgt_name);
                            }
                        }
                    }
                }

                src << get_indent();
                // When assigning to an allocatable pointer param (e.g., r = val
                // where r is thread T*), dereference it: *r = val.
                // ArrayItem accesses (r[i] = val) are handled separately and
                // already work with pointers.
                bool deref_target = false;
                bool target_is_local_alloc = false;
                bool target_is_func_array_param = false;
                if (ASR::is_a<ASR::Var_t>(*a->m_target)) {
                    ASR::symbol_t *tsym =
                        ASRUtils::symbol_get_past_external(
                            ASR::down_cast<ASR::Var_t>(a->m_target)->m_v);
                    if (alloc_pointer_params.count(tsym)) {
                        deref_target = true;
                    }
                    if (local_alloc_arrays.count(tsym)) {
                        target_is_local_alloc = true;
                    }
                    if (func_array_params.count(tsym)) {
                        target_is_func_array_param = true;
                    }
                }
                // When assigning a whole allocatable/array value to an
                // alloc_pointer_param (thread T*) or a device buffer,
                // the RHS may be a data pointer (device T*). On the device,
                // copy the first element: *target = rhs[0] or
                // target[0] = rhs.
                ASR::ttype_t *rhs_type = ASRUtils::expr_type(a->m_value);
                bool rhs_is_array_or_alloc =
                    ASRUtils::is_allocatable(rhs_type)
                    || is_array_type(rhs_type)
                    || is_array_type(
                        ASRUtils::type_get_past_allocatable(rhs_type));
                ASR::ttype_t *tgt_type = ASRUtils::expr_type(a->m_target);
                bool target_is_array_buffer =
                    !deref_target
                    && !in_inline_function
                    && ASR::is_a<ASR::Var_t>(*a->m_target)
                    && is_array_type(tgt_type)
                    && !ASRUtils::is_allocatable(tgt_type);
                // Check if RHS is a local alloc array Var (not subscripted)
                bool rhs_is_local_alloc = false;
                if (ASR::is_a<ASR::Var_t>(*a->m_value)) {
                    rhs_is_local_alloc = local_alloc_arrays.count(
                        ASRUtils::symbol_get_past_external(
                            ASR::down_cast<ASR::Var_t>(
                                a->m_value)->m_v)) > 0;
                }
                if (target_is_local_alloc && rhs_is_array_or_alloc) {
                    // Copy between local allocatable arrays
                    std::string tname = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(a->m_target)->m_v);
                    auto sit = alloc_array_sizes.find(tname);
                    auto eit = alloc_array_size_exprs.find(tname);
                    bool rhs_is_simple_var = ASR::is_a<ASR::Var_t>(
                        *a->m_value);
                    if (sit != alloc_array_sizes.end()) {
                        int64_t sz = sit->second;
                        for (int64_t ei = 0; ei < sz; ei++) {
                            visit_expr(a->m_target);
                            src << "[" << ei << "] = ";
                            if (rhs_is_simple_var) {
                                visit_expr(a->m_value);
                                src << "[" << ei << "]";
                            } else {
                                array_elem_index = ei;
                                visit_expr(a->m_value);
                                array_elem_index = -1;
                            }
                            src << ";\n";
                            if (ei + 1 < sz) src << get_indent();
                        }
                    } else if (eit != alloc_array_size_exprs.end()) {
                        src << "for (int __copy_i = 0; __copy_i < ("
                            << eit->second << "); __copy_i++) ";
                        visit_expr(a->m_target);
                        src << "[__copy_i] = ";
                        if (rhs_is_simple_var) {
                            visit_expr(a->m_value);
                            src << "[__copy_i]";
                        } else {
                            array_elem_index = -2;
                            visit_expr(a->m_value);
                            array_elem_index = -1;
                        }
                        src << ";\n";
                    } else {
                        visit_expr(a->m_target);
                        src << "[0] = ";
                        if (rhs_is_simple_var) {
                            visit_expr(a->m_value);
                            src << "[0]";
                        } else {
                            array_elem_index = 0;
                            visit_expr(a->m_value);
                            array_elem_index = -1;
                        }
                        src << ";\n";
                    }
                } else if (!target_is_local_alloc && rhs_is_local_alloc) {
                    if (target_is_array_buffer) {
                        // Target is a fixed-size array, RHS is a local
                        // alloc array: copy element-wise since C-style
                        // arrays are not assignable in device code.
                        std::string rname = ASRUtils::symbol_name(
                            ASR::down_cast<ASR::Var_t>(a->m_value)->m_v);
                        auto sit = alloc_array_sizes.find(rname);
                        auto eit = alloc_array_size_exprs.find(rname);
                        if (sit != alloc_array_sizes.end()) {
                            int64_t sz = sit->second;
                            for (int64_t ei = 0; ei < sz; ei++) {
                                visit_expr(a->m_target);
                                src << "[" << ei << "] = ";
                                visit_expr(a->m_value);
                                src << "[" << ei << "];\n";
                                if (ei + 1 < sz) src << get_indent();
                            }
                        } else if (eit != alloc_array_size_exprs.end()) {
                            src << "for (int __copy_i = 0; __copy_i < ("
                                << eit->second << "); __copy_i++) ";
                            visit_expr(a->m_target);
                            src << "[__copy_i] = ";
                            visit_expr(a->m_value);
                            src << "[__copy_i];\n";
                        } else {
                            visit_expr(a->m_target);
                            src << "[0] = ";
                            visit_expr(a->m_value);
                            src << "[0];\n";
                        }
                    } else if (ASR::is_a<ASR::StructInstanceMember_t>(
                                *a->m_target)) {
                        // Target is StructInstanceMember with allocatable
                        // array member, RHS is a local alloc array.
                        // Copy elements to the decomposed data buffer
                        // using the offsets buffer.
                        ASR::StructInstanceMember_t *sm =
                            ASR::down_cast<ASR::StructInstanceMember_t>(
                                a->m_target);
                        std::string mem_name = ASRUtils::symbol_name(
                            ASRUtils::symbol_get_past_external(sm->m_m));
                        bool handled = false;
                        if (ASR::is_a<ASR::ArrayItem_t>(*sm->m_v)) {
                            ASR::ArrayItem_t *ai =
                                ASR::down_cast<ASR::ArrayItem_t>(sm->m_v);
                            if (ASR::is_a<ASR::Var_t>(*ai->m_v)) {
                                std::string sname =
                                    ASRUtils::symbol_name(
                                        ASR::down_cast<ASR::Var_t>(
                                            ai->m_v)->m_v);
                                std::string key = sname + "." + mem_name;
                                std::string data;
                                const GpuComponentLayout *component =
                                    struct_components.find(
                                        ASR::down_cast<ASR::Var_t>(
                                            ai->m_v)->m_v, sm->m_m);
                                bool has_data = struct_member_data_param(
                                    component, key, data);
                                if (has_data && component
                                        && component->offsets) {
                                    std::string rname =
                                        ASRUtils::symbol_name(
                                            ASR::down_cast<ASR::Var_t>(
                                                a->m_value)->m_v);
                                    auto sit =
                                        alloc_array_sizes.find(rname);
                                    auto seit =
                                        alloc_array_size_exprs.find(rname);
                                    std::string idx_str =
                                        struct_array_element_index_str(ai);
                                    if (idx_str.empty()) {
                                        throw CodeGenError("gpu offload: the"
                                            " element of `" + sname + "`"
                                            " assigned here cannot be"
                                            " addressed inside a gpu"
                                            " kernel", ai->base.base.loc);
                                    }
                                    src << "{\n";
                                    indent_level++;
                                    src << get_indent() << offset_type()
                                        << " __off = "
                                        << kernel_parameter(component->offsets)
                                        << "[" << idx_str << "];\n";
                                    if (sit != alloc_array_sizes.end()) {
                                        int64_t sz = sit->second;
                                        for (int64_t ei = 0; ei < sz; ei++) {
                                            src << get_indent()
                                                << data
                                                << "[__off + " << ei
                                                << "] = ";
                                            visit_expr(a->m_value);
                                            src << "[" << ei << "];\n";
                                        }
                                    } else if (seit !=
                                            alloc_array_size_exprs.end()) {
                                        std::string loop_var = "__ei";
                                        src << get_indent() << "for (int "
                                            << loop_var << " = 0; "
                                            << loop_var << " < "
                                            << seit->second << "; "
                                            << loop_var << "++) {\n";
                                        indent_level++;
                                        src << get_indent()
                                            << data
                                            << "[__off + " << loop_var
                                            << "] = ";
                                        visit_expr(a->m_value);
                                        src << "[" << loop_var << "];\n";
                                        indent_level--;
                                        src << get_indent() << "}\n";
                                    } else {
                                        src << get_indent()
                                            << data
                                            << "[__off + 0] = ";
                                        visit_expr(a->m_value);
                                        src << "[0];\n";
                                    }
                                    indent_level--;
                                    src << get_indent() << "}\n";
                                    handled = true;
                                }
                            }
                        }
                        if (!handled) {
                            visit_expr(a->m_target);
                            src << " = ";
                            visit_expr(a->m_value);
                            src << "[0];\n";
                        }
                    } else {
                        // RHS is a local alloc array but target is a scalar
                        // (e.g., a(i) = alloc_var): index with [0]
                        visit_expr(a->m_target);
                        src << " = ";
                        visit_expr(a->m_value);
                        src << "[0];\n";
                    }
                } else if (deref_target && rhs_is_array_or_alloc) {
                    // Array copy to allocatable pointer param (e.g.,
                    // v = array_const where v is thread T*). Copy
                    // element-wise using the known size.
                    std::string tname = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(a->m_target)->m_v);
                    auto sit = alloc_array_sizes.find(tname);
                    if (sit != alloc_array_sizes.end() && sit->second > 1) {
                        for (int64_t ei = 0; ei < sit->second; ei++) {
                            visit_expr(a->m_target);
                            src << "[" << ei << "] = ";
                            visit_expr(a->m_value);
                            src << "[" << ei << "];\n";
                            if (ei + 1 < sit->second) src << get_indent();
                        }
                    } else if (ASR::is_a<ASR::Var_t>(*a->m_value)) {
                        // Target size unknown: try using the RHS
                        // array's size (e.g., r = a where a has a
                        // known func_array_size_params entry).
                        std::string rname = ASRUtils::symbol_name(
                            ASR::down_cast<ASR::Var_t>(a->m_value)->m_v);
                        auto rpit = func_array_size_params.find(rname);
                        if (rpit != func_array_size_params.end()) {
                            src << "for (int __copy_i = 0; __copy_i < "
                                << rpit->second
                                << "; __copy_i++) ";
                            visit_expr(a->m_target);
                            src << "[__copy_i] = ";
                            visit_expr(a->m_value);
                            src << "[__copy_i];\n";
                        } else {
                            auto rsit = alloc_array_sizes.find(rname);
                            if (rsit != alloc_array_sizes.end() &&
                                    rsit->second > 1) {
                                for (int64_t ei = 0;
                                        ei < rsit->second; ei++) {
                                    visit_expr(a->m_target);
                                    src << "[" << ei << "] = ";
                                    visit_expr(a->m_value);
                                    src << "[" << ei << "];\n";
                                    if (ei + 1 < rsit->second)
                                        src << get_indent();
                                }
                            } else {
                                src << "*";
                                visit_expr(a->m_target);
                                src << " = ";
                                visit_expr(a->m_value);
                                src << "[0];\n";
                            }
                        }
                    } else if (ASR::is_a<ASR::StructInstanceMember_t>(
                                *a->m_value)) {
                        ASR::StructInstanceMember_t *sm =
                            ASR::down_cast<ASR::StructInstanceMember_t>(
                                a->m_value);
                        std::string mem_name = ASRUtils::symbol_name(
                            ASRUtils::symbol_get_past_external(sm->m_m));
                        std::string size_expr;
                        if (ASR::is_a<ASR::Var_t>(*sm->m_v)) {
                            std::string sname = ASRUtils::symbol_name(
                                ASR::down_cast<ASR::Var_t>(
                                    sm->m_v)->m_v);
                            std::string key = sname + "." + mem_name;
                            auto spit =
                                func_array_size_params.find(key);
                            if (spit != func_array_size_params.end()) {
                                size_expr = spit->second;
                            }
                        }
                        if (!size_expr.empty()) {
                            src << "for (int __copy_i = 0; __copy_i < "
                                << size_expr << "; __copy_i++) ";
                            visit_expr(a->m_target);
                            src << "[__copy_i] = ";
                            visit_expr(a->m_value);
                            src << "[__copy_i];\n";
                        } else {
                            src << "*";
                            visit_expr(a->m_target);
                            src << " = ";
                            visit_expr(a->m_value);
                            src << "[0];\n";
                        }
                    } else {
                        src << "*";
                        visit_expr(a->m_target);
                        src << " = ";
                        visit_expr(a->m_value);
                        src << "[0];\n";
                    }
                } else if (target_is_func_array_param && rhs_is_array_or_alloc) {
                    // Target is an array parameter (thread T*) and RHS is
                    // a fixed-size array (e.g., struct member). Copy
                    // element-by-element using the size parameter.
                    std::string tname = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(a->m_target)->m_v);
                    auto sit = func_array_size_params.find(tname);
                    std::string size_var = (sit != func_array_size_params.end())
                        ? sit->second : "1";
                    src << "for (int __copy_i = 0; __copy_i < "
                        << size_var << "; __copy_i++) ";
                    visit_expr(a->m_target);
                    src << "[__copy_i] = ";
                    visit_expr(a->m_value);
                    src << "[__copy_i];\n";
                } else if (target_is_array_buffer) {
                    // Compute the fixed size of the target array
                    int64_t fixed_sz = 1;
                    ASR::ttype_t *tgt_inner =
                        ASRUtils::type_get_past_allocatable_pointer(tgt_type);
                    if (ASR::is_a<ASR::Array_t>(*tgt_inner)) {
                        ASR::Array_t *tarr =
                            ASR::down_cast<ASR::Array_t>(tgt_inner);
                        int64_t total = 1;
                        bool all_const = true;
                        for (size_t d = 0; d < tarr->n_dims; d++) {
                            if (tarr->m_dims[d].m_length &&
                                    ASR::is_a<ASR::IntegerConstant_t>(
                                        *tarr->m_dims[d].m_length)) {
                                total *=
                                    ASR::down_cast<ASR::IntegerConstant_t>(
                                        tarr->m_dims[d].m_length)->m_n;
                            } else {
                                all_const = false;
                                break;
                            }
                        }
                        if (all_const && total > 0) fixed_sz = total;
                    }
                    bool rhs_is_simple_var =
                        ASR::is_a<ASR::Var_t>(*a->m_value);
                    for (int64_t ei = 0; ei < fixed_sz; ei++) {
                        visit_expr(a->m_target);
                        src << "[" << ei << "] = ";
                        if (rhs_is_array_or_alloc && !rhs_is_simple_var) {
                            array_elem_index = ei;
                            visit_expr(a->m_value);
                            array_elem_index = -1;
                        } else {
                            visit_expr(a->m_value);
                            if (rhs_is_array_or_alloc) {
                                src << "[" << ei << "]";
                            }
                        }
                        src << ";\n";
                        if (ei + 1 < fixed_sz) src << get_indent();
                    }
                } else if (deref_target && !rhs_is_array_or_alloc) {
                    // Scalar broadcast to allocatable array parameter:
                    // v = 1.0 where v is thread T* with known size
                    std::string tname = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(a->m_target)->m_v);
                    auto sit = alloc_array_sizes.find(tname);
                    if (sit != alloc_array_sizes.end() && sit->second > 1) {
                        for (int64_t ei = 0; ei < sit->second; ei++) {
                            visit_expr(a->m_target);
                            src << "[" << ei << "] = ";
                            visit_expr(a->m_value);
                            src << ";\n";
                            if (ei + 1 < sit->second) src << get_indent();
                        }
                    } else {
                        src << "*";
                        visit_expr(a->m_target);
                        src << " = ";
                        visit_expr(a->m_value);
                        src << ";\n";
                    }
                } else if (target_is_local_alloc && !rhs_is_array_or_alloc) {
                    // Local alloc array target with scalar-typed RHS.
                    // This occurs when elemental functions (e.g., merge)
                    // are called with array args but return scalar type
                    // after intrinsic_function lowering. Generate
                    // element-wise assignments using the target's known
                    // alloc size.
                    std::string tname = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(a->m_target)->m_v);
                    auto sit = alloc_array_sizes.find(tname);
                    auto eit = alloc_array_size_exprs.find(tname);
                    if (sit != alloc_array_sizes.end()) {
                        int64_t sz = sit->second;
                        for (int64_t ei = 0; ei < sz; ei++) {
                            visit_expr(a->m_target);
                            src << "[" << ei << "] = ";
                            array_elem_index = ei;
                            visit_expr(a->m_value);
                            array_elem_index = -1;
                            src << ";\n";
                            if (ei + 1 < sz) src << get_indent();
                        }
                    } else if (eit != alloc_array_size_exprs.end()) {
                        std::string loop_var = "__ei";
                        src << "for (int " << loop_var << " = 0; "
                            << loop_var << " < " << eit->second
                            << "; " << loop_var << "++) {\n";
                        indent_level++;
                        src << get_indent();
                        visit_expr(a->m_target);
                        src << "[" << loop_var << "] = ";
                        array_elem_index_var = loop_var;
                        visit_expr(a->m_value);
                        array_elem_index_var.clear();
                        src << ";\n";
                        indent_level--;
                        src << get_indent() << "}\n";
                    } else {
                        visit_expr(a->m_target);
                        src << "[0] = ";
                        array_elem_index = 0;
                        visit_expr(a->m_value);
                        array_elem_index = -1;
                        src << ";\n";
                    }
                } else if (ASR::is_a<ASR::StructInstanceMember_t>(
                            *a->m_target) && rhs_is_array_or_alloc) {
                    // Target is a struct member backed by a data pointer
                    // param (e.g., r%v -> __data_r_v). Copy element-wise
                    // using the size param instead of pointer assignment.
                    ASR::StructInstanceMember_t *sm =
                        ASR::down_cast<ASR::StructInstanceMember_t>(
                            a->m_target);
                    std::string mem_name = ASRUtils::symbol_name(
                        ASRUtils::symbol_get_past_external(sm->m_m));
                    std::string size_expr;
                    if (ASR::is_a<ASR::Var_t>(*sm->m_v)) {
                        std::string sname = ASRUtils::symbol_name(
                            ASR::down_cast<ASR::Var_t>(sm->m_v)->m_v);
                        std::string key = sname + "." + mem_name;
                        std::string data;
                        auto spit = func_array_size_params.find(key);
                        if (struct_member_data_param(
                                struct_components.find(
                                    ASR::down_cast<ASR::Var_t>(
                                        sm->m_v)->m_v, sm->m_m),
                                key, data) &&
                                spit != func_array_size_params.end()) {
                            size_expr = spit->second;
                        }
                    }
                    if (!size_expr.empty()) {
                        src << "for (int __copy_i = 0; __copy_i < "
                            << size_expr << "; __copy_i++) ";
                        visit_expr(a->m_target);
                        src << "[__copy_i] = ";
                        visit_expr(a->m_value);
                        src << "[__copy_i];\n";
                    } else {
                        visit_expr(a->m_target);
                        src << " = ";
                        visit_expr(a->m_value);
                        src << ";\n";
                    }
                } else {
                    if (deref_target) {
                        src << "*";
                    }
                    visit_expr(a->m_target);
                    src << " = ";
                    visit_expr(a->m_value);
                    src << ";\n";
                }
                break;
            }
            case ASR::stmtType::If: {
                ASR::If_t *if_stmt = ASR::down_cast<ASR::If_t>(stmt);
                // On the device, ArrayIsContiguous is always true.
                // If the condition is LogicalNot(ArrayIsContiguous),
                // skip the then-branch (dead code) and only emit
                // the else-branch to avoid generating invalid device
                // code from the non-contiguous copy path.
                bool cond_always_false = false;
                if (ASR::is_a<ASR::LogicalNot_t>(*if_stmt->m_test)) {
                    ASR::LogicalNot_t *ln =
                        ASR::down_cast<ASR::LogicalNot_t>(
                            if_stmt->m_test);
                    if (ASR::is_a<ASR::ArrayIsContiguous_t>(*ln->m_arg)) {
                        cond_always_false = true;
                    }
                }
                bool cond_always_true = false;
                if (ASR::is_a<ASR::ArrayIsContiguous_t>(
                        *if_stmt->m_test)) {
                    cond_always_true = true;
                }
                if (cond_always_false) {
                    for (size_t i = 0; i < if_stmt->n_orelse; i++) {
                        visit_stmt(if_stmt->m_orelse[i]);
                    }
                } else if (cond_always_true) {
                    for (size_t i = 0; i < if_stmt->n_body; i++) {
                        visit_stmt(if_stmt->m_body[i]);
                    }
                } else {
                    src << get_indent() << "if (";
                    visit_expr(if_stmt->m_test);
                    src << ") {\n";
                    indent_level++;
                    emit_stmts(if_stmt->m_body, if_stmt->n_body);
                    indent_level--;
                    if (if_stmt->n_orelse > 0) {
                        src << get_indent() << "} else {\n";
                        indent_level++;
                        emit_stmts(if_stmt->m_orelse, if_stmt->n_orelse);
                        indent_level--;
                    }
                    src << get_indent() << "}\n";
                }
                break;
            }
            case ASR::stmtType::Stop:
            case ASR::stmtType::ErrorStop: {
                // The offload pass lowers every stop a kernel reaches into
                // a write to the launch's status buffer and a return (see
                // gpu_offload_stop.h), so none is left for a device.
                throw CodeGenError("gpu offload: a stop statement reached "
                    "the device code generator", stmt->base.loc);
            }
            case ASR::stmtType::GpuWideLoad: {
                ASR::GpuWideLoad_t *w = ASR::down_cast<ASR::GpuWideLoad_t>(stmt);
                std::vector<std::string> targets;
                for (size_t i = 0; i < w->n_targets; i++) {
                    targets.push_back(expr_str(w->m_targets[i]));
                }
                src << dialect.wide_load(get_indent(), targets,
                    expr_str(w->m_source), expr_str(w->m_array),
                    w->m_aligned ? expr_str(w->m_aligned) : "true",
                    wide_assume_aligned, wide_load_pinned(*w));
                break;
            }
            case ASR::stmtType::GpuReduceCombine: {
                emit_reduce_combine(
                    *ASR::down_cast<ASR::GpuReduceCombine_t>(stmt));
                break;
            }
            case ASR::stmtType::GpuLaneBarrier: {
                LCOMPILERS_ASSERT(current_kernel_layout != nullptr
                    && current_kernel_layout->m_lanes != nullptr);
                if (trailing_barriers.count(stmt)) break;
                if (current_fixed_lanes > 32) {
                    dialect.emit_block_barrier(src, get_indent());
                    break;
                }
                dialect.emit_lane_barrier(src, get_indent(),
                    ASRUtils::symbol_name(current_kernel_layout->m_lanes),
                    kernel_has_block_lanes());
                break;
            }
            case ASR::stmtType::Return: {
                // A Fortran RETURN in a function hands back the result
                // variable, which the device language spells out.
                if (!current_return_name.empty()) {
                    src << get_indent() << "return " << current_return_name
                        << ";\n";
                } else {
                    src << get_indent() << "return;\n";
                }
                break;
            }
            case ASR::stmtType::WhileLoop: {
                ASR::WhileLoop_t *wl = ASR::down_cast<ASR::WhileLoop_t>(stmt);
                GpuLoopFrame frame = begin_loop(wl->m_name, wl->m_body,
                    wl->n_body);
                src << get_indent() << "while (";
                visit_expr(wl->m_test);
                src << ") {\n";
                emit_loop_body(frame, wl->m_body, wl->n_body);
                break;
            }
            case ASR::stmtType::DoLoop: {
                ASR::DoLoop_t *dl = ASR::down_cast<ASR::DoLoop_t>(stmt);
                std::string aligned = wide_versioned ? std::string()
                    : wide_loads_aligned(dl->m_body, dl->n_body);
                if (!aligned.empty()
                        && combines_lanes_around_loops(dl->m_body, dl->n_body)) {
                    aligned.clear();
                }
                if (aligned.empty()) {
                    emit_do_loop(stmt);
                    break;
                }
                // The loop twice: where every vector it reads starts at a
                // multiple of 16 bytes (a test of values that no iteration
                // changes), the vectors are read without testing each, and
                // where one does not, as the statement says.
                wide_versioned = true;
                src << get_indent() << "if (" << aligned << ") {\n";
                indent_level++;
                wide_assume_aligned = true;
                emit_do_loop(stmt);
                wide_assume_aligned = false;
                indent_level--;
                src << get_indent() << "} else {\n";
                indent_level++;
                emit_do_loop(stmt);
                indent_level--;
                src << get_indent() << "}\n";
                wide_versioned = false;
                break;
            }
            case ASR::stmtType::DoConcurrentLoop: {
                ASR::DoConcurrentLoop_t *dc =
                    ASR::down_cast<ASR::DoConcurrentLoop_t>(stmt);
                LCOMPILERS_ASSERT(dc->n_head > 0);
                std::set<ASR::symbol_t*> written = loop_written(
                    dc->m_body, dc->n_body);
                for (size_t h = 0; h < dc->n_head; h++) {
                    written.insert(
                        gpu_designator_base(dc->m_head[h].m_v).root);
                }
                emit_concurrent_loops(*dc, 0, written, stmt->base.loc);
                break;
            }
            case ASR::stmtType::Exit:
            case ASR::stmtType::Cycle: {
                bool is_exit = ASR::is_a<ASR::Exit_t>(*stmt);
                const char *target = is_exit
                    ? ASR::down_cast<ASR::Exit_t>(stmt)->m_stmt_name
                    : ASR::down_cast<ASR::Cycle_t>(stmt)->m_stmt_name;
                // The loop it belongs to is loop_frames[f - 1]. The
                // offload pass turned a cycle of the offloaded loop into a
                // return and reported the exits and cycles that have no
                // lowering, so one of the loops being written is left.
                size_t f = loop_frames.size();
                if (target != nullptr && target[0] != '\0') {
                    while (f > 0 && !(loop_frames[f - 1].name != nullptr
                            && std::string(loop_frames[f - 1].name)
                                == target)) {
                        f--;
                    }
                }
                if (f == 0) {
                    throw CodeGenError("gpu offload: an exit or a cycle "
                        "that leaves no loop of the device code",
                        stmt->base.loc);
                } else if (f == loop_frames.size()) {
                    src << get_indent()
                        << (is_exit ? "break;\n" : "continue;\n");
                } else {
                    const std::string &leave = loop_frames[f - 1].leave;
                    LCOMPILERS_ASSERT(!leave.empty());
                    src << get_indent() << leave << " = "
                        << (is_exit ? 1 : 2) << ";\n";
                    src << get_indent() << "break;\n";
                }
                break;
            }
            case ASR::stmtType::BlockCall: {
                ASR::BlockCall_t *bc = ASR::down_cast<ASR::BlockCall_t>(stmt);
                ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(bc->m_m);
                GpuEmissionScope emission_scope(active_scope, block->m_symtab);
                BlockNameScope block_names(*this, block->m_symtab);
                src << get_indent() << "{\n";
                indent_level++;
                // The block writes only the declarations its body refers to.
                std::vector<GpuDeclaration> declarations;
                for (ASR::Variable_t *v : gpu_scope_declaration_order(
                        block->m_symtab, current_vla_infos)) {
                    declarations.push_back(variable_declaration(*v, [&]() {
                        // Check if this variable is a VLA backed by a
                        // workspace buffer (populated during kernel
                        // signature generation).
                        std::string vname(v->m_name);
                        auto vla_it = std::find_if(
                            current_vla_infos.begin(), current_vla_infos.end(),
                            [&](const GpuVlaWorkspace &ws) {
                                return ws.var == &v->base;
                            });
                        if (vla_it != current_vla_infos.end()) {
                            std::string elem_type_str;
                            ASR::ttype_t *vtype =
                                ASRUtils::type_get_past_allocatable(v->m_type);
                            if (ASR::is_a<ASR::Array_t>(*vtype)) {
                                elem_type_str = gpu_type(
                                    ASR::down_cast<ASR::Array_t>(
                                        vtype)->m_type);
                            }
                            if (elem_type_str.empty()
                                    || elem_type_str.find("unsupported")
                                        != std::string::npos) {
                                throw CodeGenError(
                                    "gpu offload: workspace '" + vname +
                                    "' has no gpu type of the same width");
                            }
                            // Emit a device pointer into the per-thread slice
                            std::string extent =
                                workspace_extent_str(*vla_it);
                            src << get_indent() << global_prefix()
                                << elem_type_str << "* " << vname
                                << " = " << workspace_pointer_str(*vla_it)
                                << ";\n";
                            local_alloc_arrays.insert(&v->base);
                            // Record the size expression for alloc-assign
                            // and copy-loop codegen
                            alloc_array_size_exprs[vname] = extent;
                        } else {
                            emit_local_var_decl(v);
                        }
                    }));
                }
                std::string body = captured_source([&]() {
                    emit_stmts(block->m_body, block->n_body);
                });
                src << gpu_referenced_declarations(declarations, body)
                    << body;
                indent_level--;
                src << get_indent() << "}\n";
                break;
            }
            case ASR::stmtType::AssociateBlockCall: {
                ASR::AssociateBlockCall_t *abc =
                    ASR::down_cast<ASR::AssociateBlockCall_t>(stmt);
                ASR::AssociateBlock_t *ab =
                    ASR::down_cast<ASR::AssociateBlock_t>(abc->m_m);
                GpuEmissionScope emission_scope(active_scope, ab->m_symtab);
                BlockNameScope block_names(*this, ab->m_symtab);
                src << get_indent() << "{\n";
                indent_level++;
                std::vector<GpuDeclaration> declarations;
                for (ASR::Variable_t *v : gpu_scope_declaration_order(
                        ab->m_symtab, current_vla_infos)) {
                    declarations.push_back(variable_declaration(*v,
                        [&]() { emit_local_var_decl(v); }));
                }
                std::string body = captured_source([&]() {
                    for (size_t i = 0; i < ab->n_body; i++) {
                        visit_stmt(ab->m_body[i]);
                    }
                });
                src << gpu_referenced_declarations(declarations, body)
                    << body;
                indent_level--;
                src << get_indent() << "}\n";
                break;
            }
            case ASR::stmtType::SubroutineCall: {
                ASR::SubroutineCall_t *sc =
                    ASR::down_cast<ASR::SubroutineCall_t>(stmt);
                ASR::Function_t *fn = resolve_function(sc->m_name);
                std::string call_name = fn
                    ? device_function_name(fn)
                    : std::string(ASRUtils::symbol_name(
                          ASRUtils::symbol_get_past_external(sc->m_name)));
                src << get_indent() << sanitize_name(call_name) << "(";
                bool first_arg = true;
                for (size_t i = 0; i < sc->n_args; i++) {
                    if (sc->m_args[i].m_value) {
                        if (!first_arg) src << ", ";
                        first_arg = false;
                        ASR::ttype_t *arg_type = ASRUtils::expr_type(
                            sc->m_args[i].m_value);
                        // Allocatable args correspond to pointer params
                        // in the target function; pass address of local var.
                        // But if the local var is already a fixed-size array
                        // (local_alloc_arrays), it decays to a pointer
                        // automatically, so skip the '&'.
                        // Also skip '&' when the arg is a StructInstanceMember
                        // that resolves to a data-pointer expression (already
                        // a pointer from __data + __offsets indexing).
                        if (ASRUtils::is_allocatable(arg_type)) {
                            bool skip_addr = false;
                            if (ASR::is_a<ASR::Var_t>(
                                    *sc->m_args[i].m_value)) {
                                skip_addr = local_alloc_arrays.count(
                                    ASRUtils::symbol_get_past_external(
                                        ASR::down_cast<ASR::Var_t>(
                                            sc->m_args[i].m_value)->m_v))
                                    > 0;
                            } else if (ASR::is_a<ASR::StructInstanceMember_t>(
                                    *sc->m_args[i].m_value)) {
                                ASR::StructInstanceMember_t *sm =
                                    ASR::down_cast<ASR::StructInstanceMember_t>(
                                        sc->m_args[i].m_value);
                                std::string mem_name = ASRUtils::symbol_name(
                                    ASRUtils::symbol_get_past_external(sm->m_m));
                                if (ASR::is_a<ASR::ArrayItem_t>(*sm->m_v)) {
                                    ASR::ArrayItem_t *ai =
                                        ASR::down_cast<ASR::ArrayItem_t>(sm->m_v);
                                    if (ASR::is_a<ASR::Var_t>(*ai->m_v)) {
                                        std::string arr_name = ASRUtils::symbol_name(
                                            ASR::down_cast<ASR::Var_t>(ai->m_v)->m_v);
                                        std::string key = arr_name + "." + mem_name;
                                        std::string data;
                                        skip_addr = struct_member_data_param(
                                            struct_components.find(
                                                ASR::down_cast<ASR::Var_t>(
                                                    ai->m_v)->m_v, sm->m_m),
                                            key, data);
                                    }
                                } else if (ASR::is_a<ASR::Var_t>(*sm->m_v)) {
                                    std::string sname = ASRUtils::symbol_name(
                                        ASR::down_cast<ASR::Var_t>(sm->m_v)->m_v);
                                    std::string key = sname + "." + mem_name;
                                    std::string data;
                                    skip_addr = struct_member_data_param(
                                        struct_components.find(
                                            ASR::down_cast<ASR::Var_t>(
                                                sm->m_v)->m_v, sm->m_m),
                                        key, data);
                                }
                            }
                            if (!skip_addr) {
                                src << "&";
                            }
                        }
                        visit_expr(sc->m_args[i].m_value);
                        // Only add size args when the formal param
                        // is an array (not for allocatable out params
                        // or scalar params of elemental functions).
                        bool formal_is_array = false;
                        if (fn && i < fn->n_args) {
                            ASR::Variable_t *farg =
                                ASR::down_cast<ASR::Variable_t>(
                                    ASR::down_cast<ASR::Var_t>(
                                        fn->m_args[i])->m_v);
                            formal_is_array =
                                is_array_type(farg->m_type);
                        } else {
                            formal_is_array =
                                is_array_type(arg_type)
                                && !ASRUtils::is_allocatable(arg_type);
                        }
                        if (formal_is_array) {
                            if (formal_has_size_param(fn, i)) {
                                src << ", ";
                                emit_array_size_args_for_call(
                                    sc->m_args[i].m_value, fn, i);
                            }
                        } else if (fn && i < fn->n_args
                                && allocatable_needs_extent_params(
                                    ASRUtils::symbol_type(
                                        ASR::down_cast<ASR::Var_t>(
                                            fn->m_args[i])->m_v))) {
                            src << ", ";
                            emit_allocatable_extent_args(
                                sc->m_args[i].m_value, fn, i);
                        } else if (is_struct_type(arg_type)) {
                            emit_struct_member_args_interleaved(
                                sc->m_args[i].m_value, fn, i);
                        }
                    }
                }
                src << ");\n";
                break;
            }
            case ASR::stmtType::ExplicitDeallocate: {
                // Skip deallocation on the GPU (memory managed by host)
                break;
            }
            case ASR::stmtType::Allocate: {
                // Skip allocation on the GPU — local allocatable arrays
                // are declared as fixed-size arrays based on pre-scanned
                // Allocate dimensions.
                if (ASR::down_cast<ASR::Allocate_t>(stmt)->m_source != nullptr) {
                    throw CodeGenError("gpu offload: an allocate statement "
                        "with a source expression is not supported yet",
                        stmt->base.loc);
                }
                break;
            }
            case ASR::stmtType::ImplicitDeallocate: {
                // Skip implicit deallocation on the GPU
                break;
            }
            case ASR::stmtType::Associate: {
                ASR::Associate_t *assoc = ASR::down_cast<ASR::Associate_t>(stmt);
                ASR::StructInstanceMember_t *stored_component = nullptr;
                ASR::expr_t *storage = nullptr;
                if (gpu_struct_component_storage(stmt, stored_component,
                        storage)) {
                    bind_struct_component_storage(stored_component, storage);
                    break;
                }
                last_section_size.clear();
                src << get_indent();
                visit_expr(assoc->m_target);
                src << " = ";
                emit_array_section_pointer(assoc->m_value);
                src << ";\n";
                if (ASR::is_a<ASR::Var_t>(*assoc->m_target)) {
                    // The pointer just written holds the address of the
                    // section's first element; the section's extents and
                    // strides describe the rest of it.
                    std::string tgt_name = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(assoc->m_target)->m_v);
                    if (!last_section_size.empty()) {
                        ptr_section_sizes[tgt_name] = last_section_size;
                        ptr_section_dim_sizes[tgt_name] =
                            last_section_dim_sizes;
                        register_strides(tgt_name, last_section_strides);
                    }
                    // For pointer-to-local-alloc associations, record
                    // the allocatable's size for later use
                    ASR::expr_t *assoc_val = assoc->m_value;
                    while (ASR::is_a<ASR::ArrayPhysicalCast_t>(
                            *assoc_val)) {
                        assoc_val =
                            ASR::down_cast<ASR::ArrayPhysicalCast_t>(
                                assoc_val)->m_arg;
                    }
                    if (ASR::is_a<ASR::StructInstanceMember_t>(
                            *assoc_val)) {
                        ASR::StructInstanceMember_t *sm =
                            ASR::down_cast<
                                ASR::StructInstanceMember_t>(
                                    assoc_val);
                        std::string mem_name =
                            ASRUtils::symbol_name(
                                ASRUtils::symbol_get_past_external(
                                    sm->m_m));
                        if (ASR::is_a<ASR::Var_t>(*sm->m_v)) {
                            std::string struct_name =
                                ASRUtils::symbol_name(
                                    ASR::down_cast<ASR::Var_t>(
                                        sm->m_v)->m_v);
                            bind_component_alias(
                                struct_name + "." + mem_name, tgt_name);
                        }
                    } else if (ASR::is_a<ASR::Var_t>(*assoc_val)) {
                        std::string val_name = ASRUtils::symbol_name(
                            ASR::down_cast<ASR::Var_t>(
                                assoc_val)->m_v);
                        auto sit = alloc_array_sizes.find(val_name);
                        if (sit != alloc_array_sizes.end()) {
                            ptr_section_sizes[tgt_name] =
                                std::to_string(sit->second);
                        } else {
                            auto eit =
                                alloc_array_size_exprs.find(val_name);
                            if (eit != alloc_array_size_exprs.end()) {
                                ptr_section_sizes[tgt_name] =
                                    eit->second;
                            } else if (!func_array_size_params.count(
                                    val_name)) {
                                // An array of the kernel with explicit
                                // extents, such as the gathered copy of a
                                // section an inlined procedure takes: its
                                // type has the size.
                                std::string size = explicit_array_size_str(
                                    ASRUtils::expr_type(assoc_val));
                                if (!size.empty()) {
                                    ptr_section_sizes[tgt_name] = size;
                                }
                            }
                        }
                        // Propagate func_array_size_params so that
                        // temp pointers aliased to function params
                        // inherit their size metadata.
                        if (!func_array_size_params.count(tgt_name)) {
                            auto spit =
                                func_array_size_params.find(val_name);
                            if (spit !=
                                    func_array_size_params.end()) {
                                func_array_size_params[tgt_name]
                                    = spit->second;
                                copy_dim_size_keys(val_name, tgt_name);
                            }
                        }
                    }
                }
                break;
            }
            default:
                break;
        }
    }

    void visit_expr(ASR::expr_t *expr) {
        switch (expr->type) {
            case ASR::exprType::IfExp: {
                ASR::IfExp_t *ie = ASR::down_cast<ASR::IfExp_t>(expr);
                if (ie->m_value) {
                    visit_expr(ie->m_value);
                } else {
                    src << "((";
                    visit_expr(ie->m_test);
                    src << ") ? (";
                    visit_expr(ie->m_body);
                    src << ") : (";
                    visit_expr(ie->m_orelse);
                    src << "))";
                }
                break;
            }
            case ASR::exprType::Var: {
                ASR::Var_t *v = ASR::down_cast<ASR::Var_t>(expr);
                if (in_workspace_extent && array_elem_index < 0
                        && array_elem_index_var.empty()) {
                    // A named constant in a workspace extent is written
                    // out as its value, not as its name. The pointer that
                    // strides the buffer is computed at the head of the
                    // block, ahead of the declaration the name would
                    // refer to, and the host sized the buffer by folding
                    // the same constant -- so both sides say the same
                    // number and the shader stays well-formed.
                    ASR::expr_t *k = gpu_folded_int_constant(expr);
                    if (k != nullptr) {
                        src << ASR::down_cast<ASR::IntegerConstant_t>(k)->m_n;
                        break;
                    }
                    ASR::expr_t *bound = workspace_extent_binding(v->m_v);
                    if (bound != nullptr) {
                        emit_workspace_binding(v->m_v, bound);
                        break;
                    }
                }
                src << sanitize_name(ASRUtils::symbol_name(v->m_v));
                if (array_elem_index >= 0) {
                    ASR::ttype_t *vtype = ASRUtils::expr_type(expr);
                    ASR::ttype_t *inner = ASRUtils::type_get_past_allocatable_pointer(vtype);
                    if (ASR::is_a<ASR::Array_t>(*inner)) {
                        src << "[" << array_elem_index << "]";
                    }
                } else if (!array_elem_index_var.empty()) {
                    ASR::ttype_t *vtype = ASRUtils::expr_type(expr);
                    ASR::ttype_t *inner = ASRUtils::type_get_past_allocatable_pointer(vtype);
                    if (ASR::is_a<ASR::Array_t>(*inner)) {
                        src << "[" << array_elem_index_var << "]";
                    }
                }
                break;
            }
            case ASR::exprType::IntegerConstant: {
                ASR::IntegerConstant_t *c = ASR::down_cast<ASR::IntegerConstant_t>(expr);
                // A bare literal is an int in C, so arithmetic between two
                // integer(8) constants (e.g. a flattened iteration count with
                // literal bounds) would be done, and overflow, in 32 bits,
                // and an integer(1)/(2) one would not match its kind in an
                // overloaded call. Give it the device type of its kind.
                if (c->m_n == std::numeric_limits<int64_t>::min()) {
                    // The magnitude of the most negative integer(8) is no
                    // signed literal, so it is spelled as an expression.
                    src << "(-((" << gpu_type(c->m_type) << ")"
                        << std::numeric_limits<int64_t>::max() << ") - 1)";
                } else if (ASRUtils::extract_kind_from_ttype_t(c->m_type)
                        != 4) {
                    src << "((" << gpu_type(c->m_type) << ")" << c->m_n << ")";
                } else {
                    src << c->m_n;
                }
                break;
            }
            case ASR::exprType::RealConstant: {
                ASR::RealConstant_t *c = ASR::down_cast<ASR::RealConstant_t>(expr);
                src << dialect.real_literal(c->m_r,
                    ASRUtils::extract_kind_from_ttype_t(c->m_type));
                break;
            }
            case ASR::exprType::TypeInquiry: {
                // huge, tiny, epsilon, digits, ...: a constant of the type
                // of the argument, whose value the kernel never reads.
                ASR::TypeInquiry_t *t = ASR::down_cast<ASR::TypeInquiry_t>(
                    expr);
                if (t->m_value == nullptr) {
                    throw CodeGenError("gpu offload: a type inquiry without "
                        "a value reached the device code", expr->base.loc);
                }
                visit_expr(t->m_value);
                break;
            }
            case ASR::exprType::LogicalConstant: {
                ASR::LogicalConstant_t *c = ASR::down_cast<ASR::LogicalConstant_t>(expr);
                src << (c->m_value ? "1" : "0");
                break;
            }
            case ASR::exprType::IntegerBinOp: {
                ASR::IntegerBinOp_t *op = ASR::down_cast<ASR::IntegerBinOp_t>(expr);
                bool narrow = is_narrow_integer(op->m_type);
                if (narrow) src << "((" << gpu_type(op->m_type) << ")";
                if (op->m_op == ASR::binopType::Pow) {
                    int64_t kind = ASRUtils::extract_kind_from_ttype_t(
                        op->m_type);
                    LCOMPILERS_ASSERT(integer_power_types.count(kind));
                    std::string type = gpu_type(op->m_type);
                    src << integer_power_helper(kind) << "((" << type
                        << ")(";
                    visit_expr(op->m_left);
                    src << "), (" << type << ")(";
                    visit_expr(op->m_right);
                    src << "))";
                } else if (op->m_op == ASR::binopType::LBitRShift) {
                    // A logical right shift (ishft, shiftr) fills with
                    // zeros, but `>>` on a signed integer shifts in copies
                    // of the sign bit: shift the unsigned integer of the
                    // same width.
                    src << "((" << gpu_type(op->m_type) << ")(("
                        << unsigned_gpu_type(op->m_type) << ")(";
                    visit_expr(op->m_left);
                    src << ") >> (";
                    visit_expr(op->m_right);
                    src << ")))";
                } else {
                    src << "(";
                    visit_expr(op->m_left);
                    src << " " << binop_str(op->m_op) << " ";
                    visit_expr(op->m_right);
                    src << ")";
                }
                if (narrow) src << ")";
                break;
            }
            case ASR::exprType::RealBinOp: {
                ASR::RealBinOp_t *op = ASR::down_cast<ASR::RealBinOp_t>(expr);
                ASR::expr_t *rsqrt_arg = nullptr;
                if (co.po.assume_no_runtime_errors() && !co.po.no_fast_math
                        && op->m_op == ASR::binopType::Div
                        && is_real_one(op->m_left)) {
                    rsqrt_arg = sqrt_argument(op->m_right);
                }
                if (rsqrt_arg != nullptr) {
                    // 1/sqrt(x), which the device computes in one
                    // operation, a little less exactly: a fast-math rewrite.
                    src << "rsqrt(";
                    visit_expr(rsqrt_arg);
                    src << ")";
                } else if (op->m_op == ASR::binopType::Pow) {

                    src << "pow(";
                    visit_expr(op->m_left);
                    src << ", ";
                    visit_expr(op->m_right);
                    src << ")";
                } else {
                    src << "(";
                    visit_expr(op->m_left);
                    src << " " << binop_str(op->m_op) << " ";
                    visit_expr(op->m_right);
                    src << ")";
                }
                break;
            }
            case ASR::exprType::IntegerCompare: {
                ASR::IntegerCompare_t *op = ASR::down_cast<ASR::IntegerCompare_t>(expr);
                src << "(";
                visit_expr(op->m_left);
                src << " " << cmpop_str(op->m_op) << " ";
                visit_expr(op->m_right);
                src << ")";
                break;
            }
            case ASR::exprType::RealCompare: {
                ASR::RealCompare_t *op = ASR::down_cast<ASR::RealCompare_t>(expr);
                src << "(";
                visit_expr(op->m_left);
                src << " " << cmpop_str(op->m_op) << " ";
                visit_expr(op->m_right);
                src << ")";
                break;
            }
            case ASR::exprType::IntegerUnaryMinus: {
                ASR::IntegerUnaryMinus_t *u = ASR::down_cast<ASR::IntegerUnaryMinus_t>(expr);
                bool narrow = is_narrow_integer(u->m_type);
                if (narrow) src << "((" << gpu_type(u->m_type) << ")";
                src << "(-(";
                visit_expr(u->m_arg);
                src << "))";
                if (narrow) src << ")";
                break;
            }
            case ASR::exprType::IntegerBitNot: {
                ASR::IntegerBitNot_t *u = ASR::down_cast<ASR::IntegerBitNot_t>(expr);
                bool narrow = is_narrow_integer(u->m_type);
                if (narrow) src << "((" << gpu_type(u->m_type) << ")";
                src << "(~(";
                visit_expr(u->m_arg);
                src << "))";
                if (narrow) src << ")";
                break;
            }
            case ASR::exprType::RealUnaryMinus: {
                ASR::RealUnaryMinus_t *u = ASR::down_cast<ASR::RealUnaryMinus_t>(expr);
                src << "(-(";
                visit_expr(u->m_arg);
                src << "))";
                break;
            }
            case ASR::exprType::LogicalBinOp: {
                ASR::LogicalBinOp_t *op = ASR::down_cast<ASR::LogicalBinOp_t>(expr);
                if (op->m_op != ASR::logicalbinopType::And
                        && op->m_op != ASR::logicalbinopType::Or) {
                    // .eqv., .neqv. and .xor. compare the truth values,
                    // each brought to 0 or 1 first.
                    src << "((int)(!(";
                    visit_expr(op->m_left);
                    src << (op->m_op == ASR::logicalbinopType::Eqv
                        ? ") == !(" : ") != !(");
                    visit_expr(op->m_right);
                    src << ")))";
                    break;
                }
                src << "((int)(";
                visit_expr(op->m_left);
                src << (op->m_op == ASR::logicalbinopType::And
                    ? " && " : " || ");
                visit_expr(op->m_right);
                src << "))";
                break;
            }
            case ASR::exprType::LogicalNot: {
                ASR::LogicalNot_t *n = ASR::down_cast<ASR::LogicalNot_t>(expr);
                src << "((int)(!(";
                visit_expr(n->m_arg);
                src << ")))";
                break;
            }
            case ASR::exprType::LogicalCompare: {
                ASR::LogicalCompare_t *op = ASR::down_cast<ASR::LogicalCompare_t>(expr);
                src << "((int)(";
                visit_expr(op->m_left);
                src << " " << cmpop_str(op->m_op) << " ";
                visit_expr(op->m_right);
                src << "))";
                break;
            }
            case ASR::exprType::ArrayBound: {
                ASR::ArrayBound_t *ab = ASR::down_cast<ASR::ArrayBound_t>(expr);
                if (ab->m_value) {
                    visit_expr(ab->m_value);
                } else {
                    auto widened = widened_extent_parts(ab->m_type);
                    src << widened.first;
                    // For fixed-size arrays, compute from type info
                    ASR::ttype_t *arr_type = ASRUtils::type_get_past_allocatable_pointer(
                        ASRUtils::expr_type(ab->m_v));
                    if (ASR::is_a<ASR::Array_t>(*arr_type)) {
                        ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(arr_type);
                        int dim_idx = 0;
                        if (ab->m_dim) {
                            if (ASR::is_a<ASR::IntegerConstant_t>(*ab->m_dim)) {
                                dim_idx = checked_integer_cast<int>(ASR::down_cast<ASR::IntegerConstant_t>(
                                    ab->m_dim)->m_n - 1);
                            }
                        }
                        // A deferred-shape array -- a component of a
                        // derived-type argument, or a name bound to one --
                        // has its lower bound registered with its extents.
                        std::string registered_lb = arr->n_dims > 0
                            && dim_idx >= 0 && (size_t)dim_idx < arr->n_dims
                            && !arr->m_dims[dim_idx].m_start
                            && !arr->m_dims[dim_idx].m_length
                            ? deferred_lower_bound_str(ab->m_v, arr,
                                dim_idx)
                            : "1";
                        // An assumed-shape array declared as a(lower:)
                        ASR::expr_t *declared_lb = arr->n_dims > 0
                            && dim_idx >= 0 && (size_t)dim_idx < arr->n_dims
                            && !arr->m_dims[dim_idx].m_length
                            ? arr->m_dims[dim_idx].m_start : nullptr;
                        int64_t constant_lb = 0;
                        if (ASRUtils::extract_value(declared_lb, constant_lb)
                                && constant_lb == 1) {
                            declared_lb = nullptr;
                        }
                        if (dim_idx >= 0 && (size_t)dim_idx < arr->n_dims) {
                            if (ab->m_bound == ASR::arrayboundType::LBound) {
                                if (arr->m_dims[dim_idx].m_start) {
                                    visit_expr(arr->m_dims[dim_idx].m_start);
                                } else {
                                    src << registered_lb;
                                }
                            } else {
                                // The branches below without a length
                                // render the extent of the dimension,
                                // which is its upper bound when it starts
                                // at one.
                                bool offset_extent =
                                    !arr->m_dims[dim_idx].m_length
                                    && (registered_lb != "1" || declared_lb);
                                if (declared_lb) {
                                    src << "((";
                                    visit_expr(declared_lb);
                                    src << ") + ";
                                } else if (offset_extent) {
                                    src << "((" << registered_lb << ") + ";
                                }
                                // UBound = start + length - 1
                                if (arr->m_dims[dim_idx].m_length) {
                                    src << "(";
                                    if (arr->m_dims[dim_idx].m_start) {
                                        visit_expr(arr->m_dims[dim_idx].m_start);
                                    } else {
                                        src << "1";
                                    }
                                    src << " + ";
                                    visit_expr(arr->m_dims[dim_idx].m_length);
                                    src << " - 1)";
                                } else if (ASR::is_a<ASR::StructInstanceMember_t>(*ab->m_v)) {
                                    // The upper bound of one dimension is
                                    // that dimension's extent, not the
                                    // element count of the whole component:
                                    // a rank-2 member would otherwise bound
                                    // every loop over it by rows*cols.
                                    emit_struct_member_array_size_dim(
                                        ab->m_v,
                                        ab->m_dim ? (int64_t)(dim_idx + 1)
                                                  : (int64_t)-1);
                                } else if (ASR::is_a<ASR::Var_t>(*ab->m_v)) {
                                    emit_var_upper_bound(
                                        ASRUtils::symbol_name(
                                            ASR::down_cast<ASR::Var_t>(
                                                ab->m_v)->m_v),
                                        (size_t) dim_idx,
                                        ab->base.base.loc);
                                } else if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*ab->m_v)) {
                                    // Unwrap ArrayPhysicalCast to get
                                    // the underlying Var
                                    ASR::expr_t *inner = ab->m_v;
                                    while (ASR::is_a<ASR::ArrayPhysicalCast_t>(*inner)) {
                                        inner = ASR::down_cast<ASR::ArrayPhysicalCast_t>(inner)->m_arg;
                                    }
                                    if (ASR::is_a<ASR::Var_t>(*inner)) {
                                        emit_var_upper_bound(
                                            ASRUtils::symbol_name(
                                                ASR::down_cast<ASR::Var_t>(
                                                    inner)->m_v),
                                            (size_t) dim_idx,
                                            ab->base.base.loc);
                                    } else {
                                        unresolved_upper_bound(ab->base.base.loc, "");
                                    }
                                } else {
                                    unresolved_upper_bound(ab->base.base.loc, "");
                                }
                                if (offset_extent) src << " - 1)";
                            }
                        } else {
                            src << "/* dim out of range */";
                        }
                    } else {
                        src << "/* non-array bound */";
                    }
                    src << widened.second;
                }
                break;
            }
            case ASR::exprType::BitCast: {
                emit_bit_cast(ASR::down_cast<ASR::BitCast_t>(expr));
                break;
            }
            case ASR::exprType::Cast: {
                ASR::Cast_t *c = ASR::down_cast<ASR::Cast_t>(expr);
                std::string target_type = gpu_type(c->m_type);
                src << "((" << target_type << ")";
                visit_expr(c->m_arg);
                src << ")";
                break;
            }
            case ASR::exprType::FunctionCall: {
                ASR::FunctionCall_t *fc = ASR::down_cast<ASR::FunctionCall_t>(expr);
                std::string fn_name(ASRUtils::symbol_name(
                    ASRUtils::symbol_get_past_external(fc->m_name)));
                // Handle lowered intrinsic functions
                if (fn_name.find("_lcompilers_real_") == 0 ||
                    fn_name.find("_lcompilers_dble_") == 0) {
                    std::string target = gpu_type(fc->m_type);
                    src << "((" << target << ")";
                    if (fc->n_args > 0 && fc->m_args[0].m_value) {
                        visit_expr(fc->m_args[0].m_value);
                    }
                    src << ")";
                } else if (fn_name.find("_lcompilers_nint_") == 0) {
                    // Rounds half away from zero, as Fortran does.
                    std::string target = gpu_type(fc->m_type);
                    src << "((" << target << ")round(";
                    if (fc->n_args > 0 && fc->m_args[0].m_value) {
                        visit_expr(fc->m_args[0].m_value);
                    }
                    src << "))";
                } else if (fn_name.find("_lcompilers_anint_") == 0
                        || fn_name.find("_lcompilers_aint_") == 0) {
                    // Rounds half away from zero, or toward zero, in the
                    // argument's own type, then converts to the kind of
                    // the result: one or two instructions, where the
                    // lowered function tests the sign and the range (and
                    // was left as a call where `nint` is spliced in).
                    std::string target = gpu_type(fc->m_type);
                    src << "((" << target << ")"
                        << (fn_name.find("_lcompilers_anint_") == 0
                            ? "round(" : "trunc(");
                    if (fc->n_args > 0 && fc->m_args[0].m_value) {
                        visit_expr(fc->m_args[0].m_value);
                    }
                    src << "))";
                } else if (fn_name.find("_lcompilers_int_") == 0) {
                    std::string target = gpu_type(fc->m_type);
                    src << "((" << target << ")";
                    if (fc->n_args > 0 && fc->m_args[0].m_value) {
                        visit_expr(fc->m_args[0].m_value);
                    }
                    src << ")";
                } else if (fn_name.find("_lcompilers_sqrt_") == 0) {
                    src << "sqrt(";
                    if (fc->n_args > 0 && fc->m_args[0].m_value)
                        visit_expr(fc->m_args[0].m_value);
                    src << ")";
                } else if (fn_name.find("_lcompilers_abs_") == 0) {
                    src << "abs(";
                    if (fc->n_args > 0 && fc->m_args[0].m_value)
                        visit_expr(fc->m_args[0].m_value);
                    src << ")";
                } else if (fn_name.find("_lcompilers_sin_") == 0) {
                    src << "sin(";
                    if (fc->n_args > 0 && fc->m_args[0].m_value)
                        visit_expr(fc->m_args[0].m_value);
                    src << ")";
                } else if (fn_name.find("_lcompilers_cos_") == 0) {
                    src << "cos(";
                    if (fc->n_args > 0 && fc->m_args[0].m_value)
                        visit_expr(fc->m_args[0].m_value);
                    src << ")";
                } else if (fn_name.find("_lcompilers_exp_") == 0) {
                    src << "exp(";
                    if (fc->n_args > 0 && fc->m_args[0].m_value)
                        visit_expr(fc->m_args[0].m_value);
                    src << ")";
                } else if (fn_name.find("_lcompilers_erf_") == 0) {
                    src << "_lf_erf(";
                    if (fc->n_args > 0 && fc->m_args[0].m_value)
                        visit_expr(fc->m_args[0].m_value);
                    src << ")";
                } else if (fn_name.find("_lcompilers_erfc_scaled_") == 0) {
                    src << erfc_scaled_helper(fc->m_type) << "(";
                    if (fc->n_args > 0 && fc->m_args[0].m_value)
                        visit_expr(fc->m_args[0].m_value);
                    src << ")";
                } else if (fn_name.find("_lcompilers_erfc_") == 0) {
                    src << "_lf_erfc(";
                    if (fc->n_args > 0 && fc->m_args[0].m_value)
                        visit_expr(fc->m_args[0].m_value);
                    src << ")";
                } else if (fn_name.find("_lcompilers_mod_") == 0 ||
                           fn_name.find("_lcompilers_optimization_mod_") == 0) {
                    ASR::ttype_t *type = fc->m_type;
                    if (type && type->type == ASR::ttypeType::Real) {
                        src << "fmod(";
                    } else {
                        src << "((";
                    }
                    if (fc->n_args > 0 && fc->m_args[0].m_value)
                        visit_expr(fc->m_args[0].m_value);
                    if (type && type->type == ASR::ttypeType::Real) {
                        src << ", ";
                        if (fc->n_args > 1 && fc->m_args[1].m_value)
                            visit_expr(fc->m_args[1].m_value);
                        src << ")";
                    } else {
                        src << ") % (";
                        if (fc->n_args > 1 && fc->m_args[1].m_value)
                            visit_expr(fc->m_args[1].m_value);
                        src << "))";
                    }
                } else if (fn_name.find("_lcompilers_min_") == 0 ||
                           fn_name.find("_lcompilers_min0_") == 0) {
                    {
                        std::vector<ASR::expr_t*> margs;
                        for (size_t i = 0; i < fc->n_args; i++)
                            margs.push_back(fc->m_args[i].m_value);
                        emit_min_max("min", fc->m_type, margs);
                    }
                } else if (fn_name.find("_lcompilers_max_") == 0 ||
                           fn_name.find("_lcompilers_max0_") == 0) {
                    {
                        std::vector<ASR::expr_t*> margs;
                        for (size_t i = 0; i < fc->n_args; i++)
                            margs.push_back(fc->m_args[i].m_value);
                        emit_min_max("max", fc->m_type, margs);
                    }
                } else if (fn_name.find("_lcompilers_merge_") == 0) {
                    // merge(tsource, fsource, mask) -> (mask ? tsource : fsource)
                    src << "(";
                    if (fc->n_args > 2 && fc->m_args[2].m_value)
                        visit_expr(fc->m_args[2].m_value);
                    src << " ? ";
                    if (fc->n_args > 0 && fc->m_args[0].m_value)
                        visit_expr(fc->m_args[0].m_value);
                    src << " : ";
                    if (fc->n_args > 1 && fc->m_args[1].m_value)
                        visit_expr(fc->m_args[1].m_value);
                    src << ")";
                } else {
                    // User-defined function call — emit as fn(args)
                    // Resolve to actual function name
                    ASR::Function_t *fn = resolve_function(fc->m_name);
                    std::string call_name = fn ? device_function_name(fn) : fn_name;
                    // An instruction a pass calls through an interface of
                    // its own (gpu_dp4a.cpp: `__dp4a`, `__byte_perm`) takes
                    // and gives the types of the interface; one whose C++
                    // result is of another type, as the unsigned of
                    // `__byte_perm`, is converted to the type of the call.
                    bool instruction = fn && fn->n_body == 0
                        && fn->m_return_var
                        && ASRUtils::get_FunctionType(fn)->m_deftype
                            == ASR::deftypeType::Interface
                        && ASRUtils::get_FunctionType(fn)->m_abi
                            == ASR::abiType::BindC
                        && !ASRUtils::is_array(fc->m_type)
                        && (ASRUtils::is_integer(*fc->m_type)
                            || ASRUtils::is_real(*fc->m_type));
                    if (instruction) {
                        src << "((" << gpu_type(fc->m_type) << ")";
                    }
                    src << sanitize_name(call_name) << "(";
                    bool first_arg = true;
                    for (size_t i = 0; i < fc->n_args; i++) {
                        if (fc->m_args[i].m_value) {
                            ASR::ttype_t *arg_type = ASRUtils::expr_type(
                                fc->m_args[i].m_value);
                            if (!first_arg) src << ", ";
                            first_arg = false;
                            visit_expr(fc->m_args[i].m_value);
                            // Only add size/struct args when the
                            // function's formal parameter actually
                            // expects an array or struct. Elemental
                            // functions have scalar params even when
                            // called with array arguments.
                            bool formal_is_array = false;
                            bool formal_is_struct = false;
                            if (fn && i < fn->n_args) {
                                ASR::Variable_t *farg =
                                    ASR::down_cast<ASR::Variable_t>(
                                        ASR::down_cast<ASR::Var_t>(
                                            fn->m_args[i])->m_v);
                                formal_is_array =
                                    is_array_type(farg->m_type);
                                formal_is_struct =
                                    is_struct_type(farg->m_type);
                            } else {
                                formal_is_array =
                                    is_array_type(arg_type);
                                formal_is_struct =
                                    is_struct_type(arg_type);
                            }
                            if (formal_is_array) {
                                if (formal_has_size_param(fn, i)) {
                                    src << ", ";
                                    emit_array_size_args_for_call(
                                        fc->m_args[i].m_value,
                                        fn, i);
                                }
                            } else if (fn && i < fn->n_args
                                    && allocatable_needs_extent_params(
                                        ASRUtils::symbol_type(
                                            ASR::down_cast<ASR::Var_t>(
                                                fn->m_args[i])->m_v))) {
                                src << ", ";
                                emit_allocatable_extent_args(
                                    fc->m_args[i].m_value, fn, i);
                            } else if (formal_is_struct) {
                                emit_struct_member_args_interleaved(
                                    fc->m_args[i].m_value, fn, i);
                            }
                        }
                    }
                    src << ")";
                    if (instruction) src << ")";
                }
                break;
            }
            case ASR::exprType::ArrayItem: {
                ASR::ArrayItem_t *ai = ASR::down_cast<ASR::ArrayItem_t>(expr);
                // For allocatable struct member access like s%a(i),
                // use the separate data pointer parameter instead of
                // the struct member (which is not a valid array in device code).
                bool used_data_param = false;
                if (ASR::is_a<ASR::StructInstanceMember_t>(*ai->m_v)) {
                    ASR::StructInstanceMember_t *sm =
                        ASR::down_cast<ASR::StructInstanceMember_t>(ai->m_v);
                    std::string mem_name = ASRUtils::symbol_name(
                        ASRUtils::symbol_get_past_external(sm->m_m));
                    if (ASR::is_a<ASR::Var_t>(*sm->m_v)) {
                        // Single struct: s%member(j)
                        std::string struct_name = ASRUtils::symbol_name(
                            ASR::down_cast<ASR::Var_t>(sm->m_v)->m_v);
                        std::string key = struct_name + "." + mem_name;
                        std::string data;
                        if (struct_member_data_param(
                                struct_components.find(
                                    ASR::down_cast<ASR::Var_t>(
                                        sm->m_v)->m_v, sm->m_m),
                                key, data)) {
                            src << data;
                            used_data_param = true;
                        }
                    } else if (ASR::is_a<ASR::ArrayItem_t>(*sm->m_v)) {
                        // Array-of-struct: arr(i)%member(j)
                        // Use separate data+offsets buffers:
                        // __data_arr_member[__offsets_arr_member[i-1] + (j-1)]
                        ASR::ArrayItem_t *arr_ai =
                            ASR::down_cast<ASR::ArrayItem_t>(sm->m_v);
                        if (ASR::is_a<ASR::Var_t>(*arr_ai->m_v)) {
                            std::string arr_name = ASRUtils::symbol_name(
                                ASR::down_cast<ASR::Var_t>(
                                    arr_ai->m_v)->m_v);
                            std::string key = arr_name + "." + mem_name;
                            std::string data;
                            const GpuComponentLayout *component =
                                struct_components.find(
                                    ASR::down_cast<ASR::Var_t>(
                                        arr_ai->m_v)->m_v, sm->m_m);
                            bool has_data = struct_member_data_param(
                                component, key, data);
                            if (has_data && component && component->offsets) {
                                // Emit: data[offsets[arr_idx] + member_idx]
                                std::string arr_idx_str =
                                    struct_array_element_index_str(arr_ai);
                                if (arr_idx_str.empty()) {
                                    throw CodeGenError("gpu offload: the "
                                        "element of `" + arr_name + "` "
                                        "selected here cannot be addressed "
                                        "inside a gpu kernel",
                                        ai->base.base.loc);
                                }
                                std::string sizes_param = component->sizes
                                    ? kernel_parameter(component->sizes)
                                    : std::string();
                                std::string mem_idx_str =
                                    struct_member_element_index_str(
                                        ai, arr_name, mem_name,
                                        arr_idx_str, sizes_param);
                                src << data << "["
                                    << kernel_parameter(component->offsets)
                                    << "[" << arr_idx_str << "] + "
                                    << mem_idx_str << "]";
                                // Skip the normal indexing path below
                                break;
                            }
                        }
                    }
                }
                if (!used_data_param) {
                    visit_expr(ai->m_v);
                }
                src << "[";
                // Compute linearized 0-based index for multi-dim arrays
                // Fortran: column-major, 1-based
                // Device: flat 0-based buffer
                // For a(i,j) with dims (m,n): index = (j-1)*m + (i-1)
                ASR::ttype_t *arr_type = ASRUtils::expr_type(ai->m_v);

                if (ai->n_args == 1) {
                    // 1D: simple index - lower_bound
                    ASR::expr_t *idx = ai->m_args[0].m_right ?
                        ai->m_args[0].m_right : ai->m_args[0].m_left;
                    if (idx) {
                        ASR::Array_t *arr_1d = nullptr;
                        ASR::ttype_t *inner_1d =
                            ASRUtils::type_get_past_allocatable(arr_type);
                        if (ASR::is_a<ASR::Array_t>(*inner_1d)) {
                            arr_1d = ASR::down_cast<ASR::Array_t>(inner_1d);
                        }
                        std::string lb = get_lower_bound_str(arr_1d, 0,
                            array_shape_key(ai->m_v));
                        std::vector<std::string> strides;
                        bool strided = registered_strides(
                            array_shape_key(ai->m_v), 1, strides)
                            && strides[0] != "1";
                        if (strided) src << "(" << strides[0] << " * ";
                        emit_offset_term(idx, lb);
                        if (strided) src << ")";
                    } else {
                        src << "0";
                    }
                } else {
                    // Multi-dim: linearize column-major
                    // index = (i1-1) + dim[0]*((i2-1) + dim[1]*((i3-1) + ...))
                    // Build from innermost to outermost
                    emit_linearized_index(ai, arr_type);
                }
                src << "]";
                break;
            }
            case ASR::exprType::IntrinsicElementalFunction: {
                ASR::IntrinsicElementalFunction_t *f =
                    ASR::down_cast<ASR::IntrinsicElementalFunction_t>(expr);
                emit_intrinsic(f);
                break;
            }
            case ASR::exprType::GpuThreadIndex: {
                // In a kernel with lanes, the thread index numbers the
                // iterations (gpu_vector_lanes.cpp).
                src << (kernel_has_lanes() ? dialect.lane_thread_index()
                    : dialect.thread_index());
                break;
            }
            case ASR::exprType::GpuBlockIndex: {
                src << dialect.block_index();
                break;
            }
            case ASR::exprType::GpuBlockSize: {
                src << (kernel_has_lanes() ? dialect.lane_block_size()
                    : dialect.block_size());
                break;
            }
            case ASR::exprType::GpuLaneReduce: {
                ASR::GpuLaneReduce_t *r =
                    ASR::down_cast<ASR::GpuLaneReduce_t>(expr);
                int op = r->m_op == ASR::reduction_opType::ReduceAdd ? 0
                    : r->m_op == ASR::reduction_opType::ReduceMul ? 1
                    : r->m_op == ASR::reduction_opType::ReduceMIN ? 2 : 3;
                if (r->m_width > 0) {
                    // The lanes of each group of `width` consecutive
                    // lanes of a warp, all of which run the combination.
                    src << dialect.lane_group_reduce(expr_str(r->m_arg), op,
                        r->m_width);
                    break;
                }
                src << dialect.lane_reduce(expr_str(r->m_arg), op,
                    kernel_has_lanes(), kernel_has_block_lanes());
                break;
            }
            case ASR::exprType::GpuLaneIndex: {
                src << dialect.lane_index();
                break;
            }
            case ASR::exprType::GpuLaneBroadcast: {
                ASR::GpuLaneBroadcast_t *b =
                    ASR::down_cast<ASR::GpuLaneBroadcast_t>(expr);
                // A logical travels as an integer.
                if (ASRUtils::is_logical(*b->m_type)) {
                    src << "(" << dialect.lane_broadcast("(int)("
                        + expr_str(b->m_arg) + ")", kernel_has_block_lanes())
                        << " != 0)";
                } else {
                    src << dialect.lane_broadcast(expr_str(b->m_arg),
                        kernel_has_block_lanes());
                }
                break;
            }
            case ASR::exprType::GpuAtomicFetchAdd: {
                ASR::GpuAtomicFetchAdd_t *a =
                    ASR::down_cast<ASR::GpuAtomicFetchAdd_t>(expr);
                std::string address = "&(" + expr_str(a->m_target)
                    + ")";
                src << dialect.atomic_fetch_add(address,
                    expr_str(a->m_increment));
                break;
            }
            case ASR::exprType::RealSqrt: {
                ASR::RealSqrt_t *rs = ASR::down_cast<ASR::RealSqrt_t>(expr);
                src << "sqrt(";
                visit_expr(rs->m_arg);
                src << ")";
                break;
            }
            case ASR::exprType::StructInstanceMember: {
                ASR::StructInstanceMember_t *sm =
                    ASR::down_cast<ASR::StructInstanceMember_t>(expr);
                ASR::symbol_t *mem = ASRUtils::symbol_get_past_external(sm->m_m);
                std::string mem_name = ASRUtils::symbol_name(mem);
                // For allocatable array members with a known data pointer
                // parameter, emit the data pointer instead of struct.member
                // (the struct field is just a descriptor, not the data).
                if (ASR::is_a<ASR::Var_t>(*sm->m_v)) {
                    std::string struct_name = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(sm->m_v)->m_v);
                    std::string key = struct_name + "." + mem_name;
                    std::string data;
                    if (struct_member_data_param(
                            struct_components.find(
                                ASR::down_cast<ASR::Var_t>(
                                    sm->m_v)->m_v, sm->m_m),
                            key, data)) {
                        src << data;
                        break;
                    }
                } else if (ASR::is_a<ASR::ArrayItem_t>(*sm->m_v)) {
                    // Array-of-struct: arr(i)%member as whole array
                    // Emit pointer: __data_arr_member + __offsets_arr_member[idx]
                    ASR::ArrayItem_t *arr_ai =
                        ASR::down_cast<ASR::ArrayItem_t>(sm->m_v);
                    if (ASR::is_a<ASR::Var_t>(*arr_ai->m_v)) {
                        std::string arr_name = ASRUtils::symbol_name(
                            ASR::down_cast<ASR::Var_t>(
                                arr_ai->m_v)->m_v);
                        std::string key = arr_name + "." + mem_name;
                        std::string data;
                        const GpuComponentLayout *component =
                            struct_components.find(
                                ASR::down_cast<ASR::Var_t>(
                                    arr_ai->m_v)->m_v, sm->m_m);
                        bool has_data = struct_member_data_param(
                            component, key, data);
                        if (has_data && component && component->offsets) {
                            std::string arr_idx_str =
                                struct_array_element_index_str(arr_ai);
                            if (arr_idx_str.empty()) {
                                throw CodeGenError("gpu offload: the "
                                    "element of `" + arr_name + "` "
                                    "selected here cannot be addressed "
                                    "inside a gpu kernel",
                                    sm->base.base.loc);
                            }
                            src << "(" << data << " + "
                                << kernel_parameter(component->offsets) << "["
                                << arr_idx_str << "])";
                            break;
                        }
                    }
                }
                visit_expr(sm->m_v);
                emit_parent_field_path(sm->m_v, mem_name);
                src << ".";
                src << mem_name;
                break;
            }
            case ASR::exprType::ArrayPhysicalCast: {
                ASR::ArrayPhysicalCast_t *apc =
                    ASR::down_cast<ASR::ArrayPhysicalCast_t>(expr);
                visit_expr(apc->m_arg);
                break;
            }
            case ASR::exprType::ArraySize: {
                ASR::ArraySize_t *as = ASR::down_cast<ASR::ArraySize_t>(expr);
                // Which operand carries the shape is settled once, by
                // gpu_shape_source(); the offload pre-flight and the launch
                // read it off the same operand, so the count the device
                // works out here is the one the host sized the buffer with.
                ASR::expr_t *av = gpu_shape_source(as->m_v, as->m_dim);
                if (as->m_value) {
                    visit_expr(as->m_value);
                    break;
                }
                auto widened = widened_extent_parts(as->m_type);
                src << widened.first;
                if (ASR::is_a<ASR::Var_t>(*av)) {
                    std::string arr_name = ASRUtils::symbol_name(
                        ASR::down_cast<ASR::Var_t>(av)->m_v);
                    std::string ws_size;
                    if (in_workspace_extent) {
                        ws_size = workspace_size_str(arr_name, as->m_dim);
                        if (ws_size.empty()) {
                            ws_size = associated_section_size_str(arr_name,
                                as->m_dim);
                        }
                    }
                    // `size(a, d)` asks for one dimension. The array's
                    // whole-array entry is the product of every extent, so
                    // reading it here would answer with the element count
                    // of `a` whichever dimension was asked for; ask the one
                    // lookup that knows how a single dimension is spelled,
                    // as the ArrayBound and struct-component cases do.
                    std::string dim_len;
                    int64_t dim_value = constant_dim(as->m_dim);
                    if (dim_value > 0) {
                        dim_len = looked_up_dim_extent_str(arr_name,
                            (size_t)(dim_value - 1));
                    }
                    auto it = func_array_size_params.find(arr_name);
                    if (!ws_size.empty()) {
                        src << ws_size;
                    } else if (!dim_len.empty()) {
                        src << dim_len;
                    } else if (it != func_array_size_params.end()) {
                        src << it->second;
                    } else {
                        auto pit = ptr_section_sizes.find(arr_name);
                        auto eit = alloc_array_size_exprs.find(arr_name);
                        if (pit != ptr_section_sizes.end()) {
                            src << pit->second;
                        } else if (eit != alloc_array_size_exprs.end()) {
                            src << eit->second;
                        } else {
                            ASR::ttype_t *arr_type = ASRUtils::expr_type(av);
                            if (ASR::is_a<ASR::Array_t>(*arr_type)) {
                                ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(
                                    arr_type);
                                bool first_dim = true;
                                src << "(";
                                for (size_t d = 0; d < arr->n_dims; d++) {
                                    if (dim_value > 0
                                            && (int64_t)d + 1 != dim_value) {
                                        continue;
                                    }
                                    if (arr->m_dims[d].m_length) {
                                        if (!first_dim) src << " * ";
                                        first_dim = false;
                                        visit_expr(arr->m_dims[d].m_length);
                                    }
                                }
                                if (first_dim) src << "0";
                                src << ")";
                            } else {
                                src << "/* unknown array size */";
                            }
                        }
                    }
                } else if (ASR::is_a<ASR::StructInstanceMember_t>(*av)) {
                    emit_struct_member_array_size(av, as->m_dim);
                } else if (!gpu_section_extent_ranges(av,
                        as->m_dim).empty()) {
                    emit_section_extent(av, as->m_dim);
                } else {
                    src << "/* unsupported ArraySize */";
                }
                src << widened.second;
                break;
            }
            case ASR::exprType::IntrinsicImpureFunction: {
                ASR::IntrinsicImpureFunction_t *f =
                    ASR::down_cast<ASR::IntrinsicImpureFunction_t>(expr);
                if (f->m_impure_intrinsic_id == static_cast<int64_t>(
                        ASRUtils::IntrinsicImpureFunctions::Allocated)) {
                    // On the GPU, allocated() always returns true
                    // (data is pre-allocated on host before kernel launch)
                    src << "1";
                } else {
                    src << "/* unsupported IntrinsicImpureFunction */";
                }
                break;
            }
            case ASR::exprType::ArrayIsContiguous: {
                src << "1";
                break;
            }
            case ASR::exprType::StructConstant: {
                // The value of a derived-type named constant, or of an
                // element of one, as a temporary of its device struct: it
                // can be the object of a component reference or the value
                // of an assignment, where a bare brace list is not valid.
                ASR::StructConstant_t *sc =
                    ASR::down_cast<ASR::StructConstant_t>(expr);
                ASR::symbol_t *st = ASRUtils::symbol_get_past_external(
                    sc->m_dt_sym);
                std::string init;
                size_t next_arg = 0;
                // The kernel plan declines a constant with a component the
                // device cannot be given a value of this way (see
                // gpu_struct_constant_unsupported_component).
                if (!ASR::is_a<ASR::Struct_t>(*st)
                        || !struct_constant_initializer(
                            ASR::down_cast<ASR::Struct_t>(st), sc, next_arg,
                            init)) {
                    throw CodeGenError("gpu offload: a derived-type "
                        "constant reached the device code with a component "
                        "it cannot be given a value of", expr->base.loc);
                }
                src << struct_c_name(ASR::down_cast<ASR::Struct_t>(st))
                    << init;
                break;
            }
            default:
                src << "/* unsupported expr type " << expr->type << " */";
                break;
        }
    }

    // A scalar TRANSFER between an integer and a real of the same kind
    // reads the bits of its source as the other type, which the dialect
    // spells; between two values of one type it is that value. The source
    // is first given its own device type, so that the bit cast is handed an
    // operand of exactly that width. A value folded at compile time is not
    // used: a real literal cannot spell every bit pattern.
    void emit_bit_cast(ASR::BitCast_t *bc) {
        ASR::ttype_t *from = ASRUtils::type_get_past_allocatable_pointer(
            ASRUtils::expr_type(bc->m_source));
        ASR::ttype_t *to = ASRUtils::type_get_past_allocatable_pointer(
            bc->m_type);
        if (bc->m_size != nullptr || ASRUtils::is_array(from)
                || ASRUtils::is_array(to)) {
            throw CodeGenError("gpu offload: a transfer to or from an array "
                "is not supported on the GPU", bc->base.base.loc);
        }
        bool from_numeric = ASRUtils::is_integer(*from)
            || ASRUtils::is_real(*from);
        bool to_numeric = ASRUtils::is_integer(*to) || ASRUtils::is_real(*to);
        int kind = ASRUtils::extract_kind_from_ttype_t(to);
        if (!from_numeric || !to_numeric
                || ASRUtils::extract_kind_from_ttype_t(from) != kind
                || (from->type != to->type && kind != 4 && kind != 8)) {
            throw CodeGenError("gpu offload: transfer from "
                + ASRUtils::type_to_str_with_kind(from, bc->m_source) + " to "
                + ASRUtils::type_to_str_with_kind(to, nullptr)
                + " is not supported on the GPU", bc->base.base.loc);
        }
        std::string value = "((" + gpu_type(from) + ")("
            + expr_str(bc->m_source) + "))";
        if (from->type == to->type) {
            src << value;
        } else {
            src << dialect.bit_cast(gpu_type(to), ASRUtils::is_real(*to),
                kind, value);
        }
    }

    // How an array whose type carries no extent of its own is described on
    // the device: by a size argument of the routine, by the extents of the
    // section a pointer was bound to, or by the workspace it lives in.
    // Empty when none of them knows this dimension.
    std::string looked_up_dim_extent_str(const std::string &arr_var_name,
            size_t d) {
        if (arr_var_name.empty()) return "";
        if (const ASR::gpu_kernel_argument_t *extent =
                array_extent_params.find(arr_var_name, d)) {
            return kernel_parameter(extent);
        }
        auto pit = func_array_size_params.find(
            dim_size_key(arr_var_name, d));
        if (pit != func_array_size_params.end()) return pit->second;
        auto sit = ptr_section_dim_sizes.find(arr_var_name);
        if (sit != ptr_section_dim_sizes.end() && d < sit->second.size()) {
            return sit->second[d];
        }
        return workspace_dim_str(arr_var_name, d);
    }

    // The upper bound of dimension `d` of the array named `arr_var_name`,
    // whose type carries no length of its own. The bound of one dimension
    // is that dimension's extent: an entry that measures the whole array
    // is the product of every extent, and answering with it counts a loop
    // over one dimension by the element count of all of them.
    void emit_var_upper_bound(const std::string &arr_var_name, size_t d,
            const Location &loc) {
        std::string len = looked_up_dim_extent_str(arr_var_name, d);
        if (!len.empty()) {
            src << len;
            return;
        }
        auto pit = ptr_section_sizes.find(arr_var_name);
        if (pit != ptr_section_sizes.end()) {
            src << pit->second;
            return;
        }
        auto fpit = func_array_size_params.find(arr_var_name);
        if (fpit != func_array_size_params.end()) {
            src << fpit->second;
            return;
        }
        auto eit = alloc_array_size_exprs.find(arr_var_name);
        if (eit != alloc_array_size_exprs.end()) {
            src << eit->second;
            return;
        }
        auto sit = alloc_array_sizes.find(arr_var_name);
        if (sit != alloc_array_sizes.end()) {
            src << sit->second;
            return;
        }
        unresolved_upper_bound(loc, arr_var_name);
    }

    // A name for an array in a message, when one is known.
    static std::string array_described_as(const std::string &arr_var_name) {
        if (arr_var_name.empty()) return "an array";
        return "`" + arr_var_name + "`";
    }

    // True when `rendered` is device source the kernel can evaluate, rather
    // than the placeholder visit_expr leaves behind for an expression it has
    // no lowering for.
    static bool is_renderable(const std::string &rendered) {
        return !rendered.empty()
            && rendered.find("unsupported") == std::string::npos;
    }

    // The extent of dimension `d`, which is the stride the dimensions after
    // it are counted by. A guess here does not read a neighbouring element,
    // it collapses whole dimensions onto another one, so an extent that
    // cannot be rendered is an error rather than a fallback.
    std::string dim_extent_str(ASR::Array_t *arr, size_t d,
            const std::string &arr_var_name, const Location &loc) {
        ASR::expr_t *dim_len = arr->m_dims[d].m_length;
        if (dim_len) {
            if (ASR::is_a<ASR::IntegerConstant_t>(*dim_len)) {
                return std::to_string(
                    ASR::down_cast<ASR::IntegerConstant_t>(dim_len)->m_n);
            }
            if (ASR::is_a<ASR::Var_t>(*dim_len)) {
                return ASRUtils::symbol_name(
                    ASR::down_cast<ASR::Var_t>(dim_len)->m_v);
            }
        }
        std::string len_str = looked_up_dim_extent_str(arr_var_name, d);
        if (!len_str.empty()) return len_str;
        if (dim_len) {
            // An extent of any other shape, such as `2*n`, is device source
            // of its own as long as everything it reads is in scope there.
            len_str = expr_str(dim_len);
            if (is_renderable(len_str)) return "(" + len_str + ")";
        } else if (!arr_var_name.empty()) {
            // pass_array_by_data names the extents of an assumed shape dummy
            // after the dummy itself.
            return GpuNames::dim_size(arr_var_name, d);
        }
        throw CodeGenError("gpu offload: the extent of dimension "
            + std::to_string(d + 1) + " of "
            + array_described_as(arr_var_name)
            + " is not available inside a gpu kernel", loc);
    }

    // The lower bound of dimension `d`, which the subscripts are counted
    // from. A bound that is there but cannot be rendered is an error:
    // counting from 1 instead would address a different element.
    std::string get_lower_bound_str(ASR::Array_t *arr, size_t d,
            const std::string &arr_var_name = "") {
        if (!arr || d >= arr->n_dims || !arr->m_dims[d].m_start) {
            auto it = func_array_lb_params.find(
                dim_size_key(arr_var_name, d));
            if (!arr_var_name.empty() && it != func_array_lb_params.end()) {
                return it->second;
            }
            return "1";
        }
        ASR::expr_t *start = arr->m_dims[d].m_start;
        if (ASR::is_a<ASR::IntegerConstant_t>(*start)) {
            return std::to_string(
                ASR::down_cast<ASR::IntegerConstant_t>(start)->m_n);
        }
        if (ASR::is_a<ASR::Var_t>(*start)) {
            return ASRUtils::symbol_name(
                ASR::down_cast<ASR::Var_t>(start)->m_v);
        }
        std::string lb = expr_str(start);
        if (is_renderable(lb)) return "(" + lb + ")";
        throw CodeGenError("gpu offload: the lower bound of dimension "
            + std::to_string(d + 1) + " of "
            + array_described_as(arr_var_name)
            + " is not available inside a gpu kernel", start->base.loc);
    }

    void emit_linearized_index(ASR::ArrayItem_t *ai,
                               ASR::ttype_t *arr_type) {
        ASR::Array_t *arr = nullptr;
        ASR::ttype_t *inner = ASRUtils::type_get_past_allocatable(
            ASRUtils::type_get_past_pointer(arr_type));
        if (ASR::is_a<ASR::Array_t>(*inner)) {
            arr = ASR::down_cast<ASR::Array_t>(inner);
        }
        // The key the extents and lower bounds of the array are
        // registered under: an assumed-shape dummy's own name, or
        // "var.member" for a component of a derived-type argument.
        std::string arr_var_name = array_shape_key(ai->m_v);
        std::vector<std::string> subscripts;
        std::vector<int> subscript_kinds;
        for (size_t d = 0; d < ai->n_args; d++) {
            ASR::expr_t *idx = ai->m_args[d].m_right
                ? ai->m_args[d].m_right : ai->m_args[d].m_left;
            subscripts.push_back(idx ? expr_str(idx) : "");
            subscript_kinds.push_back(idx ? subscript_kind(idx) : 4);
        }
        // A view whose elements are not laid out by its own extents is
        // stepped through by the strides it was registered with.
        std::vector<std::string> strides;
        if (registered_strides(arr_var_name, ai->n_args, strides)) {
            std::string out;
            for (size_t d = 0; d < subscripts.size(); d++) {
                if (subscripts[d].empty()) continue;
                std::string term = gpu_offset_term(subscripts[d],
                    get_lower_bound_str(arr, d, arr_var_name),
                    subscript_kinds[d], dialect.offset_kind());
                if (strides[d] != "1") {
                    term = "(" + strides[d] + " * " + term + ")";
                }
                out += out.empty() ? term : (" + " + term);
            }
            src << out;
            return;
        }
        src << gpu_linearized_index_str(subscripts, subscript_kinds,
            [&](size_t d) {
                return get_lower_bound_str(arr, d, arr_var_name);
            },
            [&](size_t d) -> std::string {
                // Only a dimension a later subscript is strided by needs
                // an extent, and only an array type has one to give.
                if (arr == nullptr || d >= arr->n_dims) return "";
                return dim_extent_str(arr, d, arr_var_name,
                    ai->base.base.loc);
            }, dialect.offset_kind());
    }

    void emit_intrinsic(ASR::IntrinsicElementalFunction_t *f) {
        using IEF = ASRUtils::IntrinsicElementalFunctions;
        int64_t id = f->m_intrinsic_id;

        if (id == static_cast<int64_t>(IEF::Sqrt)) {
            src << "sqrt(";
            visit_expr(f->m_args[0]);
            src << ")";
        } else if (id == static_cast<int64_t>(IEF::Abs)) {
            src << "abs(";
            visit_expr(f->m_args[0]);
            src << ")";
        } else if (id == static_cast<int64_t>(IEF::Sin)) {
            src << "sin(";
            visit_expr(f->m_args[0]);
            src << ")";
        } else if (id == static_cast<int64_t>(IEF::Cos)) {
            src << "cos(";
            visit_expr(f->m_args[0]);
            src << ")";
        } else if (id == static_cast<int64_t>(IEF::Tan)) {
            src << "tan(";
            visit_expr(f->m_args[0]);
            src << ")";
        } else if (id == static_cast<int64_t>(IEF::Asin)) {
            src << "asin(";
            visit_expr(f->m_args[0]);
            src << ")";
        } else if (id == static_cast<int64_t>(IEF::Acos)) {
            src << "acos(";
            visit_expr(f->m_args[0]);
            src << ")";
        } else if (id == static_cast<int64_t>(IEF::Atan)) {
            src << "atan(";
            visit_expr(f->m_args[0]);
            src << ")";
        } else if (id == static_cast<int64_t>(IEF::Sinh)) {
            src << "sinh(";
            visit_expr(f->m_args[0]);
            src << ")";
        } else if (id == static_cast<int64_t>(IEF::Cosh)) {
            src << "cosh(";
            visit_expr(f->m_args[0]);
            src << ")";
        } else if (id == static_cast<int64_t>(IEF::Tanh)) {
            src << "tanh(";
            visit_expr(f->m_args[0]);
            src << ")";
        } else if (id == static_cast<int64_t>(IEF::Exp)) {
            src << "exp(";
            visit_expr(f->m_args[0]);
            src << ")";
        } else if (id == static_cast<int64_t>(IEF::Log)) {
            src << "log(";
            visit_expr(f->m_args[0]);
            src << ")";
        } else if (id == static_cast<int64_t>(IEF::Log10)) {
            src << "log10(";
            visit_expr(f->m_args[0]);
            src << ")";
        } else if (id == static_cast<int64_t>(IEF::Trunc)) {
            src << "trunc(";
            visit_expr(f->m_args[0]);
            src << ")";
        } else if (id == static_cast<int64_t>(IEF::Mod)) {
            // mod(a,b) in Fortran → a % b for integers, fmod for reals
            ASR::ttype_t *type = ASRUtils::expr_type(f->m_args[0]);
            if (type->type == ASR::ttypeType::Real) {
                src << "fmod(";
                visit_expr(f->m_args[0]);
                src << ", ";
                visit_expr(f->m_args[1]);
                src << ")";
            } else {
                src << "(";
                visit_expr(f->m_args[0]);
                src << " % ";
                visit_expr(f->m_args[1]);
                src << ")";
            }
        } else if (id == static_cast<int64_t>(IEF::Min)) {
            emit_min_max("min", f->m_type,
                std::vector<ASR::expr_t*>(f->m_args, f->m_args + f->n_args));
        } else if (id == static_cast<int64_t>(IEF::Max)) {
            emit_min_max("max", f->m_type,
                std::vector<ASR::expr_t*>(f->m_args, f->m_args + f->n_args));
        } else if (id == static_cast<int64_t>(IEF::Real)) {
            // Real cast: just emit the argument with a float cast
            src << "((" << gpu_type(f->m_type) << ")(";
            visit_expr(f->m_args[0]);
            src << "))";
        } else if (id == static_cast<int64_t>(IEF::Erf)) {
            needs_erf_helper = true;
            src << "_lf_erf(";
            visit_expr(f->m_args[0]);
            src << ")";
        } else if (id == static_cast<int64_t>(IEF::Erfc)) {
            needs_erfc_helper = true;
            src << "_lf_erfc(";
            visit_expr(f->m_args[0]);
            src << ")";
        } else if (id == static_cast<int64_t>(IEF::ErfcScaled)) {
            src << erfc_scaled_helper(f->m_type) << "(";
            visit_expr(f->m_args[0]);
            src << ")";
        } else if (id == static_cast<int64_t>(IEF::FMA)) {
            // ASR FMA convention: args[0]=addend, args[1]*args[2]+args[0]
            src << "fma(";
            visit_expr(f->m_args[1]);
            src << ", ";
            visit_expr(f->m_args[2]);
            src << ", ";
            visit_expr(f->m_args[0]);
            src << ")";
        } else {
            src << "/* unsupported intrinsic " << id << " */(";
            if (f->n_args > 0) visit_expr(f->m_args[0]);
            src << ")";
        }
    }

    // Whether `e` has the real value 1 (`1.0`, or `1` converted to real).
    static bool is_real_one(ASR::expr_t *e) {
        ASR::expr_t *value = ASRUtils::expr_value(e);
        if (value == nullptr) value = e;
        return ASR::is_a<ASR::RealConstant_t>(*value)
            && ASR::down_cast<ASR::RealConstant_t>(value)->m_r == 1.0;
    }

    // The argument of `e` when it is the square root of one, else nullptr.
    static ASR::expr_t *sqrt_argument(ASR::expr_t *e) {
        if (ASR::is_a<ASR::RealSqrt_t>(*e)) {
            return ASR::down_cast<ASR::RealSqrt_t>(e)->m_arg;
        }
        if (ASR::is_a<ASR::IntrinsicElementalFunction_t>(*e)) {
            ASR::IntrinsicElementalFunction_t *f =
                ASR::down_cast<ASR::IntrinsicElementalFunction_t>(e);
            if (f->m_intrinsic_id == static_cast<int64_t>(
                        ASRUtils::IntrinsicElementalFunctions::Sqrt)
                    && f->n_args == 1 && ASRUtils::is_real(
                        *ASRUtils::expr_type(f->m_args[0]))) {
                return f->m_args[0];
            }
        }
        if (ASR::is_a<ASR::FunctionCall_t>(*e)) {
            ASR::FunctionCall_t *fc = ASR::down_cast<ASR::FunctionCall_t>(e);
            std::string name = ASRUtils::symbol_name(
                ASRUtils::symbol_get_past_external(fc->m_name));
            if (name.find("_lcompilers_sqrt_") == 0 && fc->n_args == 1
                    && fc->m_args[0].m_value != nullptr) {
                return fc->m_args[0].m_value;
            }
        }
        return nullptr;
    }

    std::string binop_str(ASR::binopType op) {
        switch (op) {
            case ASR::binopType::Add: return "+";
            case ASR::binopType::Sub: return "-";
            case ASR::binopType::Mul: return "*";
            case ASR::binopType::Div: return "/";
            case ASR::binopType::BitAnd: return "&";
            case ASR::binopType::BitOr: return "|";
            case ASR::binopType::BitXor: return "^";
            case ASR::binopType::BitLShift: return "<<";
            case ASR::binopType::BitRShift: return ">>";
            default: throw CodeGenError("binop_str: operator " +
                std::to_string(op) + " not implemented");
        }
    }

    std::string cmpop_str(ASR::cmpopType op) {
        switch (op) {
            case ASR::cmpopType::Eq: return "==";
            case ASR::cmpopType::NotEq: return "!=";
            case ASR::cmpopType::Lt: return "<";
            case ASR::cmpopType::LtE: return "<=";
            case ASR::cmpopType::Gt: return ">";
            case ASR::cmpopType::GtE: return ">=";
        }
        throw CodeGenError("cmpop_str: operator " +
            std::to_string(op) + " not implemented");
    }
};

} // namespace LCompilers

#include <libasr/codegen/gpu_kernel_signature.h>

#endif // LFORTRAN_ASR_TO_GPU_C_H
