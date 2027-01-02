#include <iostream>
#include <chrono>
#include <iomanip>
#include <climits>

#include <libasr/asr.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/wasm_visitor.h>
#include <libasr/codegen/asr_to_wasm.h>
#include <libasr/codegen/wasm_assembler.h>

#include <libasr/pass/pass_manager.h>
#include <libasr/pass/intrinsic_function_registry.h>

#define INCLUDE_RUNTIME_FUNC(fn)                 \
    if (m_rt_func_used_idx[fn] == -1) {          \
        m_rt_func_used_idx[fn] = rt_funcs_seq_order++;  \
    }                                            \

// #define SHOW_ASR

#ifdef SHOW_ASR
#include <libasr/pickle.h>
#endif

namespace LCompilers {

namespace {

// This exception is used to abort the visitor pattern when an error occurs.
class CodeGenAbort {};

// Local exception that is only used in this file to exit the visitor
// pattern and caught later (not propagated outside)
class CodeGenError {
   public:
    diag::Diagnostic d;

   public:
    CodeGenError(const std::string &msg)
        : d{diag::Diagnostic(msg, diag::Level::Error, diag::Stage::CodeGen)} {}

    CodeGenError(const std::string &msg, const Location &loc)
        : d{diag::Diagnostic(msg, diag::Level::Error, diag::Stage::CodeGen,
                             {diag::Label("", {loc})})} {}
};

}  // namespace

// Platform dependent fast unique hash:
static uint64_t get_hash(ASR::asr_t *node) { return (uint64_t)node; }

struct SymbolFuncInfo {
    bool needs_declaration;
    bool intrinsic_function;
    uint32_t index;
    uint32_t no_of_params;
    ASR::Variable_t *return_var;
    Vec<ASR::Variable_t *> referenced_vars;
};

static_assert(std::is_standard_layout<SymbolFuncInfo>::value);
static_assert(std::is_trivial<SymbolFuncInfo>::value);

enum RT_FUNCS {
    print_i64 = 0,
    print_f64 = 1,
    add_c32 = 2,
    add_c64 = 3,
    sub_c32 = 4,
    sub_c64 = 5,
    mul_c32 = 6,
    mul_c64 = 7,
    abs_c32 = 9,
    abs_c64 = 10,
    equal_c32 = 11,
    equal_c64 = 12,
    string_cmp = 13,
    fmod_f32 = 14,
    fmod_f64 = 15,
    string_alloc = 16,
    string_section_assign = 17,
    NO_OF_RT_FUNCS = 18,
};

enum GLOBAL_VAR {
    cur_mem_loc = 0,
    tmp_reg_i32 = 1,
    tmp_reg2_i32 = 2,
    tmp_reg_i64 = 3,
    tmp_reg2_i64 = 4,
    tmp_reg_f32 = 5,
    tmp_reg2_f32 = 6,
    tmp_reg_f64 = 7,
    tmp_reg2_f64 = 8,
    GLOBAL_VARS_CNT = 9
};

enum IMPORT_FUNC {
    proc_exit = 0,
    fd_write = 1,
    IMPORT_FUNCS_CNT = 2
};

std::string import_fn_to_str(IMPORT_FUNC fn) {
    switch(fn) {
        case (IMPORT_FUNC::proc_exit): return "proc_exit";
        case (IMPORT_FUNC::fd_write): return "fd_write";
        default: throw CodeGenError("Unknown import function");
    }
}

class ASRToWASMVisitor : public ASR::BaseVisitor<ASRToWASMVisitor> {
   public:
    Allocator &m_al;
    diag::Diagnostics &diag;

    SymbolFuncInfo cur_sym_info;
    bool is_prototype_only;
    bool is_local_vars_only;
    ASR::Function_t* main_func;
    WASMAssembler m_wa;
    std::vector<wasm::var_type> local_vars;

    uint32_t avail_mem_loc;
    uint32_t digits_mem_loc;
    uint32_t min_no_pages;
    uint32_t max_no_pages;
    uint32_t rt_funcs_seq_order;

    std::map<uint64_t, uint32_t> m_var_idx_map;
    std::map<uint64_t, uint32_t> m_global_var_idx_map;
    std::map<uint64_t, SymbolFuncInfo> m_func_name_idx_map;
    std::map<std::string, uint32_t> m_string_to_iov_loc_map;

    std::vector<uint32_t> m_compiler_globals;
    std::vector<uint32_t> m_import_func_idx_map;
    std::vector<void (LCompilers::ASRToWASMVisitor::*)()> m_rt_funcs_map;
    std::vector<int> m_rt_func_used_idx;

    // The constructs being written that an EXIT or a CYCLE can leave,
    // innermost last: the loops, and the BLOCK and named IF constructs.
    // `exit_lvl` and `cycle_lvl` are the levels (WASMAssembler::nest_lvl
    // inside them) of the labels that leaving the construct and going to the
    // next iteration of the loop branch to.
    struct ConstructFrame {
        const char *name;
        bool is_loop;
        int exit_lvl;
        int cycle_lvl;
    };
    std::vector<ConstructFrame> construct_frames;

    // The first of the three locals that the counted loop with the head
    // holds its end, its step and the number of iterations left in.
    std::map<const ASR::do_loop_head_t*, uint32_t> m_loop_locals;

   public:
    ASRToWASMVisitor(Allocator &al, diag::Diagnostics &diagnostics)
        : m_al(al), diag(diagnostics), m_wa(al) {
        is_prototype_only = false;
        is_local_vars_only = false;
        main_func = nullptr;
        avail_mem_loc = 0;

        min_no_pages = 1000;  // fixed 64 Mb memory currently
        max_no_pages = 1000;  // fixed 64 Mb memory currently

        m_compiler_globals.resize(GLOBAL_VARS_CNT);
        m_import_func_idx_map.resize(IMPORT_FUNCS_CNT);
        m_rt_funcs_map.resize(NO_OF_RT_FUNCS);
        m_rt_func_used_idx = std::vector<int>(NO_OF_RT_FUNCS, -1);
    }

    void import_function(IMPORT_FUNC fn,
            std::vector<wasm::var_type> param_types,
            std::vector<wasm::var_type> result_types) {
        int func_idx = m_wa.emit_func_type(param_types, result_types);
        m_import_func_idx_map[fn] = func_idx;
        m_wa.emit_import_fn( "wasi_snapshot_preview1", import_fn_to_str(fn), func_idx);
    }

    void import_function(ASR::Function_t* fn) {
        if (ASRUtils::get_FunctionType(fn)->m_abi != ASR::abiType::BindJS) return;

        emit_function_prototype(*fn);
        m_wa.emit_import_fn("js", fn->m_name,
            m_func_name_idx_map[get_hash((ASR::asr_t*) fn)].index);
    }

    void emit_imports(SymbolTable *global_scope) {
        using namespace wasm;

        avail_mem_loc += 4; /* initial 4 bytes to store return values of wasi funcs*/
        import_function(proc_exit, {i32}, {});
        import_function(fd_write, {i32, i32, i32, i32}, {i32});

        // In WASM: The indices of the imports precede the indices of other
        // definitions in the same index space. Therefore, declare the import
        // functions before defined functions
        for (auto &item : global_scope->get_scope()) {
            if (ASR::is_a<ASR::Program_t>(*item.second)) {
                ASR::Program_t *p = ASR::down_cast<ASR::Program_t>(item.second);
                for (auto &item : p->m_symtab->get_scope()) {
                    if (ASR::is_a<ASR::Function_t>(*item.second)) {
                        ASR::Function_t *fn = ASR::down_cast<ASR::Function_t>(item.second);
                        import_function(fn);
                    }
                }
            } else if (ASR::is_a<ASR::Module_t>(*item.second)) {
                ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(item.second);
                for (auto &item : m->m_symtab->get_scope()) {
                    if (ASR::is_a<ASR::Function_t>(*item.second)) {
                        ASR::Function_t *fn = ASR::down_cast<ASR::Function_t>(item.second);
                        import_function(fn);
                    }
                }
            } else if (ASR::is_a<ASR::Function_t>(*item.second)) {
                ASR::Function_t *fn = ASR::down_cast<ASR::Function_t>(item.second);
                import_function(fn);
            }
        }
    }

    void emit_print_int() {
        using namespace wasm;
        m_wa.define_func({i64}, {}, {i64, i64, i64, i64}, "print_i64", [&](){
            // locals 0 is given parameter
            // locals 1 is digits_cnt
            // locals 2 is divisor (in powers of 10)
            // locals 3 is loop counter (counts upto digits_cnt (which is decreasing))
            // locals 4 is extra copy of given parameter

            m_wa.emit_if_else([&](){
                m_wa.emit_local_get(0);
                m_wa.emit_i64_const(0);
                m_wa.emit_i64_eq();
            }, [&](){
                emit_call_fd_write(1, "0", 1, 0);
                m_wa.emit_return();
            }, [&](){});

            m_wa.emit_if_else([&](){
                m_wa.emit_local_get(0);
                m_wa.emit_i64_const(0);
                m_wa.emit_i64_lt_s();
            }, [&](){
                emit_call_fd_write(1, "-", 1, 0);
                m_wa.emit_local_get(0);
                m_wa.emit_i64_const(-1);
                m_wa.emit_i64_mul();
                m_wa.emit_local_set(0);
            }, [&](){});

            m_wa.emit_local_get(0);
            m_wa.emit_local_set(4);
            m_wa.emit_i64_const(0);
            m_wa.emit_local_set(1);

            m_wa.emit_loop([&](){
                m_wa.emit_local_get(0);
                m_wa.emit_i64_const(0);
                m_wa.emit_i64_gt_s();
            }, [&](){
                m_wa.emit_local_get(1);
                m_wa.emit_i64_const(1);
                m_wa.emit_i64_add();
                m_wa.emit_local_set(1);
                m_wa.emit_local_get(0);
                m_wa.emit_i64_const(10);
                m_wa.emit_i64_div_s();
                m_wa.emit_local_set(0);
            });

            m_wa.emit_loop([&](){
                m_wa.emit_local_get(1);
                m_wa.emit_i64_const(0);
                m_wa.emit_i64_gt_s();
            }, [&](){
                m_wa.emit_local_get(1);
                m_wa.emit_i64_const(1);
                m_wa.emit_i64_sub();
                m_wa.emit_local_set(1);

                m_wa.emit_i64_const(1);
                m_wa.emit_local_set(2);
                m_wa.emit_i64_const(0);
                m_wa.emit_local_set(3);

                m_wa.emit_loop([&](){
                    m_wa.emit_local_get(3);
                    m_wa.emit_local_get(1);
                    m_wa.emit_i64_lt_s();
                }, [&](){
                    m_wa.emit_local_get(3);
                    m_wa.emit_i64_const(1);
                    m_wa.emit_i64_add();
                    m_wa.emit_local_set(3);
                    m_wa.emit_local_get(2);
                    m_wa.emit_i64_const(10);
                    m_wa.emit_i64_mul();
                    m_wa.emit_local_set(2);
                });


                m_wa.emit_local_get(4);
                m_wa.emit_local_get(2);
                m_wa.emit_i64_div_s();
                m_wa.emit_i64_const(10);
                m_wa.emit_i64_rem_s();

                /* The digit is on stack */
                m_wa.emit_i64_const(12 /* 4 + 4 + 4 (iov vec + str size)*/);
                m_wa.emit_i64_mul();
                m_wa.emit_i64_const(digits_mem_loc);
                m_wa.emit_i64_add();
                m_wa.emit_local_set(0); // temporary save

                {
                    m_wa.emit_i32_const(1); // file type: 1 for stdout
                    m_wa.emit_local_get(0); // use stored digit
                    m_wa.emit_i32_wrap_i64();
                    m_wa.emit_i32_const(1); // size of iov vector
                    m_wa.emit_i32_const(0); // mem_loction to return no. of bytes written
                    // call WASI fd_write
                    m_wa.emit_call(m_import_func_idx_map[fd_write]);
                    m_wa.emit_drop();
                }

            });
            m_wa.emit_return();
        });
    }

    void emit_print_float() {
        using namespace wasm;
        m_wa.define_func({f64}, {}, {i64, i64, i64}, "print_f64", [&](){
            m_wa.emit_if_else([&](){
                m_wa.emit_local_get(0);
                m_wa.emit_f64_const(0);
                m_wa.emit_f64_lt();
            }, [&](){
                emit_call_fd_write(1, "-", 1, 0);
                m_wa.emit_local_get(0);
                m_wa.emit_f64_const(-1);
                m_wa.emit_f64_mul();
                m_wa.emit_local_set(0);
            }, [&](){});

            m_wa.emit_local_get(0);
            m_wa.emit_i64_trunc_f64_s();
            m_wa.emit_call(m_rt_func_used_idx[print_i64]);
            emit_call_fd_write(1, ".", 1, 0);

            m_wa.emit_local_get(0);
            m_wa.emit_local_get(0);
            m_wa.emit_i64_trunc_f64_s();
            m_wa.emit_f64_convert_i64_s();
            m_wa.emit_f64_sub();
            m_wa.emit_f64_const(1e8);
            m_wa.emit_f64_mul();
            m_wa.emit_i64_trunc_f64_s();
            m_wa.emit_local_set(2); /* save the current fractional part value */
            m_wa.emit_local_get(2);
            m_wa.emit_local_set(3); /* save the another copy */

            m_wa.emit_i64_const(0);
            m_wa.emit_local_set(1); // digits_cnt

            m_wa.emit_loop([&](){
                m_wa.emit_local_get(2);
                m_wa.emit_i64_const(0);
                m_wa.emit_i64_gt_s();
            }, [&](){
                m_wa.emit_local_get(1);
                m_wa.emit_i64_const(1);
                m_wa.emit_i64_add();
                m_wa.emit_local_set(1);

                m_wa.emit_local_get(2);
                m_wa.emit_f64_convert_i64_s();
                m_wa.emit_i64_const(10);
                m_wa.emit_f64_convert_i64_s();
                m_wa.emit_f64_div();
                m_wa.emit_i64_trunc_f64_s();
                m_wa.emit_local_set(2);
            });

            m_wa.emit_loop([&](){
                m_wa.emit_local_get(1);
                m_wa.emit_i64_const(8);
                m_wa.emit_i64_lt_s();
            }, [&](){
                m_wa.emit_local_get(1);
                m_wa.emit_i64_const(1);
                m_wa.emit_i64_add();
                m_wa.emit_local_set(1);

                emit_call_fd_write(1, "0", 1, 0);
            });

            m_wa.emit_local_get(3);
            m_wa.emit_call(m_rt_func_used_idx[print_i64]);
            m_wa.emit_return();
        });
    }

    void emit_complex_add_32() {
        using namespace wasm;
        m_wa.define_func({f32, f32, f32, f32}, {f32, f32}, {}, "add_c32", [&](){
            m_wa.emit_local_get(0);
            m_wa.emit_local_get(2);
            m_wa.emit_f32_add();

            m_wa.emit_local_get(1);
            m_wa.emit_local_get(3);
            m_wa.emit_f32_add();
            m_wa.emit_return();
        });
    }

    void emit_complex_add_64() {
        using namespace wasm;
        m_wa.define_func({f64, f64, f64, f64}, {f64, f64}, {}, "add_c64", [&](){
            m_wa.emit_local_get(0);
            m_wa.emit_local_get(2);
            m_wa.emit_f64_add();

            m_wa.emit_local_get(1);
            m_wa.emit_local_get(3);
            m_wa.emit_f64_add();
            m_wa.emit_return();
        });
    }

    void emit_complex_sub_32() {
        using namespace wasm;
        m_wa.define_func({f32, f32, f32, f32}, {f32, f32}, {}, "sub_c32", [&](){
            m_wa.emit_local_get(0);
            m_wa.emit_local_get(2);
            m_wa.emit_f32_sub();

            m_wa.emit_local_get(1);
            m_wa.emit_local_get(3);
            m_wa.emit_f32_sub();
            m_wa.emit_return();
        });
    }

    void emit_complex_sub_64() {
        using namespace wasm;
        m_wa.define_func({f64, f64, f64, f64}, {f64, f64}, {}, "sub_c64", [&](){
            m_wa.emit_local_get(0);
            m_wa.emit_local_get(2);
            m_wa.emit_f64_sub();

            m_wa.emit_local_get(1);
            m_wa.emit_local_get(3);
            m_wa.emit_f64_sub();
            m_wa.emit_return();
        });
    }

    void emit_complex_mul_32() {
        using namespace wasm;
        m_wa.define_func({f32, f32, f32, f32}, {f32, f32}, {}, "mul_c32", [&](){
            m_wa.emit_local_get(0);
            m_wa.emit_local_get(2);
            m_wa.emit_f32_mul();

            m_wa.emit_local_get(1);
            m_wa.emit_local_get(3);
            m_wa.emit_f32_mul();

            m_wa.emit_f32_sub();

            m_wa.emit_local_get(0);
            m_wa.emit_local_get(3);
            m_wa.emit_f32_mul();

            m_wa.emit_local_get(1);
            m_wa.emit_local_get(2);
            m_wa.emit_f32_mul();

            m_wa.emit_f32_add();
            m_wa.emit_return();
        });
    }

    void emit_complex_mul_64() {
        using namespace wasm;
        m_wa.define_func({f64, f64, f64, f64}, {f64, f64}, {}, "mul_c64", [&](){
            m_wa.emit_local_get(0);
            m_wa.emit_local_get(2);
            m_wa.emit_f64_mul();

            m_wa.emit_local_get(1);
            m_wa.emit_local_get(3);
            m_wa.emit_f64_mul();

            m_wa.emit_f64_sub();

            m_wa.emit_local_get(0);
            m_wa.emit_local_get(3);
            m_wa.emit_f64_mul();

            m_wa.emit_local_get(1);
            m_wa.emit_local_get(2);
            m_wa.emit_f64_mul();

            m_wa.emit_f64_add();
            m_wa.emit_return();
        });
    }

    void emit_complex_abs_32() {
        using namespace wasm;
        m_wa.define_func({f32, f32}, {f32}, {}, "abs_c32", [&](){
            m_wa.emit_local_get(0);
            m_wa.emit_local_get(0);
            m_wa.emit_f32_mul();

            m_wa.emit_local_get(1);
            m_wa.emit_local_get(1);
            m_wa.emit_f32_mul();

            m_wa.emit_f32_add();
            m_wa.emit_f32_sqrt();
            m_wa.emit_return();
        });
    }

    void emit_complex_abs_64() {
        using namespace wasm;
        m_wa.define_func({f64, f64}, {f64}, {}, "abs_c64", [&](){
            m_wa.emit_local_get(0);
            m_wa.emit_local_get(0);
            m_wa.emit_f64_mul();

            m_wa.emit_local_get(1);
            m_wa.emit_local_get(1);
            m_wa.emit_f64_mul();

            m_wa.emit_f64_add();
            m_wa.emit_f64_sqrt();
            m_wa.emit_return();
        });
    }

    void emit_complex_equal_32() {
        using namespace wasm;
        m_wa.define_func({f32, f32, f32, f32}, {i32}, {}, "equal_c32", [&](){
            m_wa.emit_local_get(0);
            m_wa.emit_local_get(2);
            m_wa.emit_f32_eq();

            m_wa.emit_local_get(1);
            m_wa.emit_local_get(3);
            m_wa.emit_f32_eq();

            m_wa.emit_i32_and();
            m_wa.emit_return();
        });
    }

    void emit_complex_equal_64() {
        using namespace wasm;
        m_wa.define_func({f64, f64, f64, f64}, {i32}, {}, "equal_c64", [&](){
            m_wa.emit_local_get(0);
            m_wa.emit_local_get(2);
            m_wa.emit_f64_eq();

            m_wa.emit_local_get(1);
            m_wa.emit_local_get(3);
            m_wa.emit_f64_eq();

            m_wa.emit_i32_and();
            m_wa.emit_return();
        });
    }

    // The exact remainder of x by y with the sign of x, as the C `fmod`:
    // subtract the largest power-of-two multiple of |y| not above the
    // remainder until it is below |y|. Every operation is exact.
    template <typename Ops>
    void emit_fmod(wasm::var_type ty, const std::string &name, const Ops &o) {
        m_wa.define_func({ty, ty}, {ty}, {ty, ty}, name, [&](){
            // locals 0 is x, 1 is y, 2 is the remainder, 3 is the multiple of |y|
            // NaN result: x is infinite or NaN, y is zero or NaN.
            m_wa.emit_if_else([&](){
                m_wa.emit_local_get(0);
                m_wa.emit_local_get(0);
                o.sub();
                o.zero();
                o.ne();
                m_wa.emit_local_get(1);
                m_wa.emit_local_get(1);
                o.ne();
                m_wa.emit_i32_or();
                m_wa.emit_local_get(1);
                o.zero();
                o.eq();
                m_wa.emit_i32_or();
            }, [&](){
                m_wa.emit_local_get(0);
                m_wa.emit_local_get(1);
                o.mul();
                m_wa.emit_local_set(2);
                m_wa.emit_local_get(2);
                m_wa.emit_local_get(2);
                o.div();
                m_wa.emit_return();
            }, [&](){});
            // y is infinite: the remainder is x.
            m_wa.emit_if_else([&](){
                m_wa.emit_local_get(1);
                m_wa.emit_local_get(1);
                o.sub();
                o.zero();
                o.ne();
            }, [&](){
                m_wa.emit_local_get(0);
                m_wa.emit_return();
            }, [&](){});
            m_wa.emit_local_get(0);
            o.abs();
            m_wa.emit_local_set(2);
            m_wa.emit_local_get(1);
            o.abs();
            m_wa.emit_local_set(1);
            m_wa.emit_loop([&](){
                m_wa.emit_local_get(2);
                m_wa.emit_local_get(1);
                o.ge();
            }, [&](){
                m_wa.emit_local_get(1);
                m_wa.emit_local_set(3);
                m_wa.emit_loop([&](){
                    m_wa.emit_local_get(3);
                    m_wa.emit_local_get(3);
                    o.add();
                    m_wa.emit_local_get(2);
                    o.le();
                }, [&](){
                    m_wa.emit_local_get(3);
                    m_wa.emit_local_get(3);
                    o.add();
                    m_wa.emit_local_set(3);
                });
                m_wa.emit_local_get(2);
                m_wa.emit_local_get(3);
                o.sub();
                m_wa.emit_local_set(2);
            });
            m_wa.emit_local_get(2);
            m_wa.emit_local_get(0);
            o.copysign();
            m_wa.emit_return();
        });
    }

    void emit_fmod_32() {
        struct Ops {
            WASMAssembler &w;
            void sub() const { w.emit_f32_sub(); }
            void add() const { w.emit_f32_add(); }
            void mul() const { w.emit_f32_mul(); }
            void div() const { w.emit_f32_div(); }
            void zero() const { w.emit_f32_const(0); }
            void ne() const { w.emit_f32_ne(); }
            void eq() const { w.emit_f32_eq(); }
            void ge() const { w.emit_f32_ge(); }
            void le() const { w.emit_f32_le(); }
            void abs() const { w.emit_f32_abs(); }
            void copysign() const { w.emit_f32_copysign(); }
        };
        emit_fmod(wasm::f32, "fmod_f32", Ops{m_wa});
    }

    void emit_fmod_64() {
        struct Ops {
            WASMAssembler &w;
            void sub() const { w.emit_f64_sub(); }
            void add() const { w.emit_f64_add(); }
            void mul() const { w.emit_f64_mul(); }
            void div() const { w.emit_f64_div(); }
            void zero() const { w.emit_f64_const(0); }
            void ne() const { w.emit_f64_ne(); }
            void eq() const { w.emit_f64_eq(); }
            void ge() const { w.emit_f64_ge(); }
            void le() const { w.emit_f64_le(); }
            void abs() const { w.emit_f64_abs(); }
            void copysign() const { w.emit_f64_copysign(); }
        };
        emit_fmod(wasm::f64, "fmod_f64", Ops{m_wa});
    }

    void emit_string_cmp() {
        using namespace wasm;
        m_wa.define_func({i32, i32}, {i32}, {i32, i32, i32, i32, i32, i32}, "string_cmp", [&](){
            /*
                local 0 (param 0): string 1 (s1)
                local 1 (param 1): string 2 (s2)
                local 2: len(s1)
                local 3: len(s2)
                local 4: min(len(s1), len(s2))
                local 5: loop variable
                local 6: temp variable to store s1[i] - s2[i]
                local 7: return variable
            */

            m_wa.emit_local_get(0);
            m_wa.emit_i32_load(mem_align::b8, 4);
            m_wa.emit_local_set(2);

            m_wa.emit_local_get(1);
            m_wa.emit_i32_load(mem_align::b8, 4);
            m_wa.emit_local_set(3);

            m_wa.emit_if_else([&](){
                m_wa.emit_local_get(2);
                m_wa.emit_local_get(3);
                m_wa.emit_i32_le_s();
            }, [&](){
                m_wa.emit_local_get(2);
                m_wa.emit_local_set(4);
            }, [&](){
                m_wa.emit_local_get(3);
                m_wa.emit_local_set(4);
            });

            m_wa.emit_i32_const(0);
            m_wa.emit_local_set(5);

            m_wa.emit_loop([&](){
                m_wa.emit_local_get(5);
                m_wa.emit_local_get(4);
                m_wa.emit_i32_lt_s();
            }, [&](){
                m_wa.emit_local_get(0);
                m_wa.emit_local_get(5);
                m_wa.emit_i32_add();
                m_wa.emit_i32_load8_u(mem_align::b8, 8);

                m_wa.emit_local_get(1);
                m_wa.emit_local_get(5);
                m_wa.emit_i32_add();
                m_wa.emit_i32_load8_u(mem_align::b8, 8);

                m_wa.emit_i32_sub();
                m_wa.emit_local_set(6);

                m_wa.emit_local_get(6);
                m_wa.emit_i32_const(0);
                m_wa.emit_i32_ne();

                // branch to end of if, if char diff not equal to 0
                m_wa.emit_br_if(m_wa.nest_lvl - m_wa.cur_loop_nest_lvl - 2U);

                m_wa.emit_local_get(5);
                m_wa.emit_i32_const(1);
                m_wa.emit_i32_add();
                m_wa.emit_local_set(5);
            });

            m_wa.emit_if_else([&](){
                m_wa.emit_local_get(5);
                m_wa.emit_local_get(4);
                m_wa.emit_i32_lt_s();
            }, [&](){
                m_wa.emit_local_get(6);
                m_wa.emit_local_set(7);
            }, [&](){
                m_wa.emit_local_get(2);
                m_wa.emit_local_get(3);
                m_wa.emit_i32_sub();
                m_wa.emit_local_set(7);
            });

            m_wa.emit_local_get(7);
            m_wa.emit_return();
        });
    }

    void emit_string_alloc() {
        using namespace wasm;
        uint32_t heap_start = (avail_mem_loc + 3U) & ~3U;
        m_wa.define_func({i32}, {i32}, {i32}, "string_alloc", [&](){
            /*
                local 0 (param 0): len
                local 1: ptr (allocated IOV address)
            */
            m_wa.emit_if_else([&](){
                m_wa.emit_local_get(0);
                m_wa.emit_i32_const(0);
                m_wa.emit_i32_lt_s();
            }, [&](){
                m_wa.emit_i32_const(0);
                m_wa.emit_local_set(0);
            }, [&](){});

            m_wa.emit_if_else([&](){
                m_wa.emit_global_get(m_compiler_globals[cur_mem_loc]);
                m_wa.emit_i32_eqz();
            }, [&](){
                m_wa.emit_i32_const(heap_start);
                m_wa.emit_global_set(m_compiler_globals[cur_mem_loc]);
            }, [&](){});

            m_wa.emit_global_get(m_compiler_globals[cur_mem_loc]);
            m_wa.emit_local_set(1);

            // Store IOV: [ptr + 0] = ptr + 8 (data), [ptr + 4] = len
            m_wa.emit_local_get(1);
            m_wa.emit_local_get(1);
            m_wa.emit_i32_const(8);
            m_wa.emit_i32_add();
            m_wa.emit_i32_store(mem_align::b8, 0);

            m_wa.emit_local_get(1);
            m_wa.emit_local_get(0);
            m_wa.emit_i32_store(mem_align::b8, 4);

            // Advance cur_mem_loc to 4-byte aligned address past [IOV | chars]
            m_wa.emit_local_get(1);
            m_wa.emit_local_get(0);
            m_wa.emit_i32_add();
            m_wa.emit_i32_const(11);
            m_wa.emit_i32_add();
            m_wa.emit_i32_const(-4);
            m_wa.emit_i32_and();
            m_wa.emit_global_set(m_compiler_globals[cur_mem_loc]);

            m_wa.emit_local_get(1);
            m_wa.emit_return();
        });
    }

    void emit_string_section_assign() {
        using namespace wasm;
        m_wa.define_func({i32, i32, i32, i32}, {}, {i32, i32, i32, i32, i32},
                "string_section_assign", [&](){
            /*
                local 0 (param 0): dst IOV ptr
                local 1 (param 1): start (1-based)
                local 2 (param 2): end (1-based)
                local 3 (param 3): src IOV ptr
                local 4: dst_data = load_i32(dst + 0) + start - 1
                local 5: src_data = load_i32(src + 0)
                local 6: src_len = load_i32(src + 4)
                local 7: sec_len = end - start + 1
                local 8: loop counter i
            */
            m_wa.emit_local_get(2);
            m_wa.emit_local_get(1);
            m_wa.emit_i32_sub();
            m_wa.emit_i32_const(1);
            m_wa.emit_i32_add();
            m_wa.emit_local_set(7);

            m_wa.emit_local_get(0);
            m_wa.emit_i32_load(mem_align::b8, 0);
            m_wa.emit_local_get(1);
            m_wa.emit_i32_add();
            m_wa.emit_i32_const(1);
            m_wa.emit_i32_sub();
            m_wa.emit_local_set(4);

            m_wa.emit_local_get(3);
            m_wa.emit_i32_load(mem_align::b8, 0);
            m_wa.emit_local_set(5);

            m_wa.emit_local_get(3);
            m_wa.emit_i32_load(mem_align::b8, 4);
            m_wa.emit_local_set(6);

            m_wa.emit_i32_const(0);
            m_wa.emit_local_set(8);

            m_wa.emit_loop([&](){
                m_wa.emit_local_get(8);
                m_wa.emit_local_get(7);
                m_wa.emit_i32_lt_s();
            }, [&](){
                m_wa.emit_if_else([&](){
                    m_wa.emit_local_get(8);
                    m_wa.emit_local_get(6);
                    m_wa.emit_i32_lt_s();
                }, [&](){
                    m_wa.emit_local_get(4);
                    m_wa.emit_local_get(8);
                    m_wa.emit_i32_add();
                    m_wa.emit_local_get(5);
                    m_wa.emit_local_get(8);
                    m_wa.emit_i32_add();
                    m_wa.emit_i32_load8_u(mem_align::b8, 0);
                    m_wa.emit_i32_store8(mem_align::b8, 0);
                }, [&](){
                    m_wa.emit_local_get(4);
                    m_wa.emit_local_get(8);
                    m_wa.emit_i32_add();
                    m_wa.emit_i32_const(32); // space padding
                    m_wa.emit_i32_store8(mem_align::b8, 0);
                });

                m_wa.emit_local_get(8);
                m_wa.emit_i32_const(1);
                m_wa.emit_i32_add();
                m_wa.emit_local_set(8);
            });
        });
    }

    void declare_global_var(ASR::Variable_t* v) {
        if (v->m_type->type == ASR::ttypeType::TypeParameter) {
            // Ignore type variables
            return;
        }
        reject_common_block_variable(*v);

        using namespace wasm;
        uint32_t global_var_idx = UINT_MAX;
        ASR::ttype_t* v_m_type = ASRUtils::type_get_past_array(v->m_type);
        int kind = ASRUtils::extract_kind_from_ttype_t(v->m_type);
        switch (v_m_type->type){
            case ASR::ttypeType::Integer: {
                uint64_t init_val = 0;
                if (v->m_value && ASR::is_a<ASR::IntegerConstant_t>(*v->m_value)) {
                    init_val = ASR::down_cast<ASR::IntegerConstant_t>(v->m_value)->m_n;
                }
                switch (kind) {
                    case 4: global_var_idx = m_wa.declare_global_var(i32, init_val); break;
                    case 8: global_var_idx = m_wa.declare_global_var(i64, init_val); break;
                    default: throw CodeGenError("Declare Global: Unsupported Integer kind");
                }
                break;
            }
            case ASR::ttypeType::Real: {
                double init_val = 0.0;
                if (v->m_value) {
                    init_val = ASR::down_cast<ASR::RealConstant_t>(v->m_value)->m_r;
                }
                switch (kind) {
                    case 4: global_var_idx = m_wa.declare_global_var(f32, init_val); break;
                    case 8: global_var_idx = m_wa.declare_global_var(f64, init_val); break;
                    default: throw CodeGenError("Declare Global: Unsupported Real kind");
                }
                break;
            }
            case ASR::ttypeType::Logical: {
                bool init_val = false;
                if (v->m_value) {
                    init_val = ASR::down_cast<ASR::LogicalConstant_t>(v->m_value)->m_value;
                }
                switch (kind) {
                    case 4: global_var_idx = m_wa.declare_global_var(i32, init_val); break;
                    default: throw CodeGenError("Declare Global: Unsupported Logical kind");
                }
                break;
            }
            case ASR::ttypeType::String: {
                std::string init_val = "";
                if (v->m_value) {
                    init_val = ASR::down_cast<ASR::StringConstant_t>(v->m_value)->m_s;
                }
                emit_string(init_val);
                switch (kind) {
                    case 1:
                        global_var_idx = m_wa.declare_global_var(i32, m_string_to_iov_loc_map[init_val]);
                        break;
                    default: throw CodeGenError("Declare Global: Unsupported String kind");
                }
                break;
            }
            default: {
                diag.codegen_warning_label("Declare Global: Type "
                 + ASRUtils::type_to_str_fortran_symbol(v_m_type, v->m_type_declaration) + " not yet supported", {v->base.base.loc}, "");
                global_var_idx = m_wa.declare_global_var(i32, 0);
            }
        }
        LCOMPILERS_ASSERT(global_var_idx < UINT_MAX);
        m_global_var_idx_map[get_hash((ASR::asr_t *)v)] = global_var_idx;
    }

    // The frames through which internal procedures reach the variables of
    // their host (see nested_vars) need addressable variables and derived
    // types, which this backend does not have.
    void reject_host_frames(SymbolTable *symtab) {
        for (auto &item : symtab->get_scope()) {
            if (!ASR::is_a<ASR::Variable_t>(*item.second)) {
                continue;
            }
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(item.second);
            if (ASRUtils::is_frame_type(v->m_type_declaration) ||
                    ASRUtils::is_host_associated(*v)) {
                throw CodeGenError("host association is not supported by the "
                    "wasm backend yet", v->base.base.loc);
            }
        }
    }

    void declare_symbols(const ASR::TranslationUnit_t &x) {
        {
            // Process intrinsic modules in the right order
            std::vector<std::string> build_order =
                ASRUtils::determine_module_dependencies(x);
            for (auto &item : build_order) {
                LCOMPILERS_ASSERT(x.m_symtab->get_scope().find(item) !=
                                x.m_symtab->get_scope().end());
                ASR::symbol_t *mod = x.m_symtab->get_symbol(item);
                this->visit_symbol(*mod);
            }
        }

        // Process procedures first:
        declare_all_functions(*x.m_symtab);

        // then the main program:
        for (auto &item : x.m_symtab->get_scope()) {
            if (ASR::is_a<ASR::Program_t>(*item.second)) {
                visit_symbol(*item.second);
            }
        }
    }

    void visit_IfExp(const ASR::IfExp_t &x) {
        throw CodeGenError("conditional expressions are not supported by the wasm backend",
            x.base.base.loc);
    }

    void visit_TranslationUnit(const ASR::TranslationUnit_t &x) {
        // A translation unit initializer has to run before main, which only
        // a target with a startup hook of its own can arrange. Nothing that
        // reaches this backend sets one today — it comes from a saved coarray
        // of an external procedure — so say so rather than quietly dropping
        // the initialization on the floor.
        if (x.m_global_init != nullptr) {
            throw CodeGenError("a startup initializer of the translation unit "
                "is not supported by this backend");
        }
        for (auto &item : x.m_symtab->get_scope()) {
            if (ASR::is_a<ASR::BlockData_t>(*item.second)) {
                throw CodeGenError("BLOCK DATA is not supported by the WASM backend",
                    item.second->base.loc);
            }
        }
        // All loose statements must be converted to a function, so the items
        // must be empty:
        LCOMPILERS_ASSERT(x.n_items == 0);

        emit_imports(x.m_symtab);

        m_wa.emit_declare_mem(min_no_pages, max_no_pages);
        m_wa.emit_export_mem("memory", 0 /* mem_idx */);

        m_compiler_globals[cur_mem_loc] = m_wa.declare_global_var(wasm::var_type::i32, 0);
        m_compiler_globals[tmp_reg_i32] = m_wa.declare_global_var(wasm::var_type::i32, 0);
        m_compiler_globals[tmp_reg2_i32] = m_wa.declare_global_var(wasm::var_type::i32, 0);
        m_compiler_globals[tmp_reg_i64] = m_wa.declare_global_var(wasm::var_type::i64, 0);
        m_compiler_globals[tmp_reg2_i64] = m_wa.declare_global_var(wasm::var_type::i64, 0);
        m_compiler_globals[tmp_reg_f32] = m_wa.declare_global_var(wasm::var_type::f32, 0);
        m_compiler_globals[tmp_reg2_f32] = m_wa.declare_global_var(wasm::var_type::f32, 0);
        m_compiler_globals[tmp_reg_f64] = m_wa.declare_global_var(wasm::var_type::f64, 0);
        m_compiler_globals[tmp_reg2_f64] = m_wa.declare_global_var(wasm::var_type::f64, 0);

        emit_string(" ");
        emit_string("\n");
        emit_string("-");
        emit_string(".");
        emit_string("(");
        emit_string(")");
        emit_string(",");
        digits_mem_loc = avail_mem_loc;
        for (int i = 0; i < 10; i++) {
            emit_string(std::to_string(i));
        }

        m_rt_funcs_map[print_i64] = &ASRToWASMVisitor::emit_print_int;
        m_rt_funcs_map[print_f64] = &ASRToWASMVisitor::emit_print_float;
        m_rt_funcs_map[add_c32] = &ASRToWASMVisitor::emit_complex_add_32;
        m_rt_funcs_map[add_c64] = &ASRToWASMVisitor::emit_complex_add_64;
        m_rt_funcs_map[sub_c32] = &ASRToWASMVisitor::emit_complex_sub_32;
        m_rt_funcs_map[sub_c64] = &ASRToWASMVisitor::emit_complex_sub_64;
        m_rt_funcs_map[mul_c32] = &ASRToWASMVisitor::emit_complex_mul_32;
        m_rt_funcs_map[mul_c64] = &ASRToWASMVisitor::emit_complex_mul_64;
        m_rt_funcs_map[abs_c32] = &ASRToWASMVisitor::emit_complex_abs_32;
        m_rt_funcs_map[abs_c64] = &ASRToWASMVisitor::emit_complex_abs_64;
        m_rt_funcs_map[equal_c32] = &ASRToWASMVisitor::emit_complex_equal_32;
        m_rt_funcs_map[equal_c64] = &ASRToWASMVisitor::emit_complex_equal_64;
        m_rt_funcs_map[string_cmp] = &ASRToWASMVisitor::emit_string_cmp;
        m_rt_funcs_map[fmod_f32] = &ASRToWASMVisitor::emit_fmod_32;
        m_rt_funcs_map[fmod_f64] = &ASRToWASMVisitor::emit_fmod_64;
        m_rt_funcs_map[string_alloc] = &ASRToWASMVisitor::emit_string_alloc;
        m_rt_funcs_map[string_section_assign] = &ASRToWASMVisitor::emit_string_section_assign;

        {
            // Pre-declare all functions first, then generate code
            // Otherwise some function might not be found.
            is_prototype_only = true;
            declare_symbols(x);
            is_prototype_only = false;

            rt_funcs_seq_order = m_wa.get_no_of_types();
        }
        declare_symbols(x);


        std::vector<std::pair<uint32_t, int>> ordered_rt_funcs_type_idx;
        for (int i = 0; i < NO_OF_RT_FUNCS; i++) {
            if (m_rt_func_used_idx[i] != -1) {
                ordered_rt_funcs_type_idx.push_back(std::make_pair(m_rt_func_used_idx[i], i));
            }
        }

        sort(ordered_rt_funcs_type_idx.begin(), ordered_rt_funcs_type_idx.end());

        for (auto rt_func:ordered_rt_funcs_type_idx) {
            (this->*m_rt_funcs_map[rt_func.second])();
        }
    }

    void declare_all_functions(const SymbolTable &symtab) {
        for (auto &item : symtab.get_scope()) {
            if (ASR::is_a<ASR::Function_t>(*item.second)) {
                ASR::Function_t *s =
                    ASR::down_cast<ASR::Function_t>(item.second);
                this->visit_Function(*s);
            }
        }
    }

    void declare_all_variables(const SymbolTable &symtab) {
        for (auto &item : symtab.get_scope()) {
            if (ASR::is_a<ASR::Variable_t>(*item.second)) {
                ASR::Variable_t *s = ASR::down_cast<ASR::Variable_t>(item.second);
                declare_global_var(s);
            }
        }
    }

    void visit_Module(const ASR::Module_t &x) {
        // Generate the bodies of functions and subroutines
        declare_all_functions(*x.m_symtab);

        if (is_prototype_only) {
            declare_all_variables(*x.m_symtab);
        }
    }

    void visit_Program(const ASR::Program_t &x) {
        // Generate main program code
        if (main_func == nullptr) {
            main_func = ASR::down_cast2<ASR::Function_t>(ASRUtils::make_Function_t_util(
                m_al, x.base.base.loc, x.m_symtab, s2c(m_al, "_start"),
                nullptr, 0, nullptr, 0, x.m_body, x.n_body, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Implementation, nullptr, false, false, false, false, false,
                nullptr, 0, false, false, false));
        }
        this->visit_Function(*main_func);
    }

    void get_var_type(ASR::Variable_t *v, std::vector<wasm::var_type> &type_vec) {
        using namespace wasm;

        bool is_array = ASRUtils::is_array(v->m_type);

        if (ASRUtils::is_pointer(v->m_type)) {
            ASR::ttype_t *t2 =
                ASR::down_cast<ASR::Pointer_t>(v->m_type)->m_type;
            if (ASRUtils::is_integer(*t2)) {
                ASR::Integer_t *t = ASR::down_cast<ASR::Integer_t>(t2);
                diag.codegen_warning_label(
                    "Pointers are not currently supported", {v->base.base.loc},
                    "emitting integer for now");
                if (t->m_kind == 4) {
                    type_vec.push_back(i32);
                } else if (t->m_kind == 8) {
                    type_vec.push_back(i64);
                } else {
                    throw CodeGenError(
                        "Integers of kind 4 and 8 only supported");
                }
            } else {
                diag.codegen_error_label("Type '" +
                                             ASRUtils::type_to_str_python_symbol(v->m_type, v->m_type_declaration) +
                                             "' not supported",
                                         {v->base.base.loc}, "");
                throw CodeGenAbort();
            }
        } else {
            ASR::ttype_t* ttype = v->m_type;
            if (ASRUtils::is_integer(*ttype)) {
                ASR::Integer_t *v_int =
                    ASR::down_cast<ASR::Integer_t>(ASRUtils::type_get_past_array(ttype));
                if (is_array) {
                    type_vec.push_back(i32);
                } else {
                    if (v_int->m_kind == 4) {
                        type_vec.push_back(i32);
                    } else if (v_int->m_kind == 8) {
                        type_vec.push_back(i64);
                    } else {
                        throw CodeGenError(
                            "Integers of kind 4 and 8 only supported");
                    }
                }
            } else if (ASRUtils::is_real(*ttype)) {
                ASR::Real_t *v_float = ASR::down_cast<ASR::Real_t>(
                    ASRUtils::type_get_past_array(ttype));

                if (is_array) {
                    type_vec.push_back(i32);
                } else {
                    if (v_float->m_kind == 4) {
                        type_vec.push_back(f32);
                    } else if (v_float->m_kind == 8) {
                        type_vec.push_back(f64);
                    } else {
                        throw CodeGenError(
                            "Floating Points of kind 4 and 8 only supported");
                    }
                }
            } else if (ASRUtils::is_logical(*ttype)) {
                ASR::Logical_t *v_logical =
                    ASR::down_cast<ASR::Logical_t>(
                        ASRUtils::type_get_past_array(ttype));

                if (is_array) {
                    type_vec.push_back(i32);
                } else {
                    // All Logicals are represented as i32 in WASM
                    if (v_logical->m_kind == 4) {
                        type_vec.push_back(i32);
                    } else {
                        throw CodeGenError("Logicals of kind 4 only supported");
                    }
                }
            } else if (ASRUtils::is_character(*ttype)) {
                ASR::String_t *v_int =
                    ASR::down_cast<ASR::String_t>(
                        ASRUtils::extract_type(ttype));

                if (is_array) {
                    type_vec.push_back(i32);
                } else {
                    if (v_int->m_kind == 1) {
                        /*  String is stored as string in memory.
                            The variable points to this location in memory
                        */
                        type_vec.push_back(i32);
                    } else {
                        throw CodeGenError(
                            "character(kind=" + std::to_string(v_int->m_kind) +
                            ") is not supported by the WASM backend, only kind 1 is",
                            v->base.base.loc);
                    }
                }
            } else if (ASRUtils::is_complex(*ttype)) {
                ASR::Complex_t *v_comp =
                    ASR::down_cast<ASR::Complex_t>(
                        ASRUtils::type_get_past_array(ttype));

                if (is_array) {
                    type_vec.push_back(i32);
                } else {
                    if (v_comp->m_kind == 4) {
                        type_vec.push_back(f32);
                        type_vec.push_back(f32);
                    } else if (v_comp->m_kind == 8) {
                        type_vec.push_back(f64);
                        type_vec.push_back(f64);
                    } else {
                        throw CodeGenError(
                            "Complex numbers of kind 4 and 8 only supported yet");
                    }
                }
            } else {
                diag.codegen_warning_label("Unsupported variable type: " +
                        ASRUtils::type_to_str_fortran_symbol(v->m_type, v->m_type_declaration), {v->base.base.loc},
                        "Only integer, floats, logical and complex supported currently");
                type_vec.push_back(i32);
            }
        }
    }

    bool isLocalVar(ASR::Variable_t *v) {
        return (v->m_intent == ASRUtils::intent_local ||
                v->m_intent == ASRUtils::intent_return_var);
    }

    // A variable in a common block has no storage of its own, and this
    // backend does not lay out the storage of common blocks.
    void reject_common_block_variable(const ASR::Variable_t &v) {
        if (ASR::CommonBlock_t *block = ASRUtils::get_common_block(&v)) {
            throw CodeGenError("COMMON blocks are not supported by the WASM backend",
                block->base.base.loc);
        }
    }

    void get_local_vars(SymbolTable* symtab) {
        for (auto &item : symtab->get_scope()) {
            if (ASR::is_a<ASR::Variable_t>(*item.second)) {
                ASR::Variable_t *v =
                    ASR::down_cast<ASR::Variable_t>(item.second);
                reject_common_block_variable(*v);
                if (isLocalVar(v)) {
                    m_var_idx_map[get_hash((ASR::asr_t *)v)] = checked_integer_cast<uint32_t>(cur_sym_info.no_of_params + local_vars.size());
                    get_var_type(v, local_vars);
                }
            }
        }
    }

    // Gives the counted loops among `body` the locals of m_loop_locals.
    // Loops that are not nested in each other share them, so a set of
    // locals is made for each depth of nesting and type of index.
    void get_loop_locals(ASR::stmt_t **body, size_t n_body) {
        class LoopHeads : public ASR::BaseWalkVisitor<LoopHeads> {
        public:
            // Each counted head with the number of counted heads around it.
            std::vector<std::pair<const ASR::do_loop_head_t*, size_t>> heads;
            size_t depth = 0;

            void visit_DoLoop(const ASR::DoLoop_t &x) {
                bool counted = x.m_head.m_v != nullptr;
                if (counted) heads.push_back({&x.m_head, depth++});
                ASR::BaseWalkVisitor<LoopHeads>::visit_DoLoop(x);
                if (counted) depth--;
            }

            void visit_DoConcurrentLoop(const ASR::DoConcurrentLoop_t &x) {
                for (size_t i = 0; i < x.n_head; i++) {
                    heads.push_back({&x.m_head[i], depth++});
                }
                ASR::BaseWalkVisitor<LoopHeads>::visit_DoConcurrentLoop(x);
                depth -= x.n_head;
            }

            void visit_BlockCall(const ASR::BlockCall_t &x) {
                ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(x.m_m);
                for (size_t i = 0; i < block->n_body; i++) {
                    visit_stmt(*block->m_body[i]);
                }
            }

            void visit_expr(const ASR::expr_t &/*x*/) {}
            void visit_ttype(const ASR::ttype_t &/*x*/) {}
        };
        LoopHeads loops;
        for (size_t i = 0; i < n_body; i++) {
            loops.visit_stmt(*body[i]);
        }
        std::map<std::pair<size_t, wasm::var_type>, uint32_t> sets;
        for (auto &[head, depth] : loops.heads) {
            wasm::var_type type = loop_index_type(*head);
            auto set = sets.find({depth, type});
            if (set == sets.end()) {
                uint32_t first = checked_integer_cast<uint32_t>(
                    cur_sym_info.no_of_params + local_vars.size());
                set = sets.insert({{depth, type}, first}).first;
                local_vars.insert(local_vars.end(), 3, type);
            }
            m_loop_locals[head] = set->second;
        }
    }

    // The WASM type of the index of the counted loop `head`.
    wasm::var_type loop_index_type(const ASR::do_loop_head_t &head) {
        ASR::ttype_t *type = ASRUtils::expr_type(head.m_v);
        if (!ASR::is_a<ASR::Var_t>(*head.m_v) || !ASRUtils::is_integer(*type)) {
            throw CodeGenError("the WASM backend supports only an integer "
                "variable as the index of a DO loop", head.m_v->base.loc);
        }
        int kind = ASRUtils::extract_kind_from_ttype_t(type);
        if (kind != 4 && kind != 8) {
            throw CodeGenError("Integers of kind 4 and 8 only supported",
                head.m_v->base.loc);
        }
        return kind == 8 ? wasm::var_type::i64 : wasm::var_type::i32;
    }

    void emit_var_get(ASR::Variable_t *v) {
        uint64_t hash = get_hash((ASR::asr_t *)v);
        if (m_var_idx_map.find(hash) != m_var_idx_map.end()) {
            uint32_t var_idx = m_var_idx_map[hash];
            m_wa.emit_local_get(var_idx);
            if (ASRUtils::is_complex(*v->m_type) && !ASRUtils::is_array(v->m_type)) {
                // get the imaginary part
                m_wa.emit_local_get(var_idx + 1u);
            }
        } else if (m_global_var_idx_map.find(hash) != m_global_var_idx_map.end()) {
            uint32_t var_idx = m_global_var_idx_map[hash];
            m_wa.emit_global_get(var_idx);
            if (ASRUtils::is_complex(*v->m_type) && !ASRUtils::is_array(v->m_type)) {
                // get the imaginary part
                m_wa.emit_global_get(var_idx + 1u);
            }
        } else {
            throw CodeGenError("Variable " + std::string(v->m_name) + " not declared");
        }
    }

    void emit_var_set(ASR::Variable_t *v) {
        uint64_t hash = get_hash((ASR::asr_t *)v);
        if (m_var_idx_map.find(hash) != m_var_idx_map.end()) {
            uint32_t var_idx = m_var_idx_map[hash];
            if (ASRUtils::is_complex(*v->m_type) && !ASRUtils::is_array(v->m_type)) {
                // set the imaginary part
                m_wa.emit_local_set(var_idx + 1u);
            }
            m_wa.emit_local_set(var_idx);
        } else if (m_global_var_idx_map.find(hash) != m_global_var_idx_map.end()) {
            uint32_t var_idx = m_global_var_idx_map[hash];
            if (ASRUtils::is_complex(*v->m_type) && !ASRUtils::is_array(v->m_type)) {
                // set the imaginary part
                m_wa.emit_global_set(var_idx + 1u);
            }
            m_wa.emit_global_set(var_idx);
        } else {
            throw CodeGenError("Variable " + std::string(v->m_name) + " not declared");
        }
    }

    void initialize_local_vars(SymbolTable* symtab) {
        // initialize the value for local variables if initialization exists
        for (auto &item : symtab->get_scope()) {
            if (ASR::is_a<ASR::Variable_t>(*item.second)) {
                ASR::Variable_t *v =
                    ASR::down_cast<ASR::Variable_t>(item.second);
                if (isLocalVar(v)) {
                    if (v->m_symbolic_value) {
                        this->visit_expr(*v->m_symbolic_value);
                        emit_var_set(v);
                    } else if (ASRUtils::is_array(v->m_type)) {
                        uint32_t kind =
                            ASRUtils::extract_kind_from_ttype_t(v->m_type);

                        Vec<uint32_t> array_dims;
                        get_array_dims(*v, array_dims);

                        uint32_t total_array_size = 1;
                        for (auto &dim : array_dims) {
                            total_array_size *= dim;
                        }

                        m_wa.emit_i32_const(avail_mem_loc);
                        emit_var_set(v);

                        if (ASRUtils::is_complex(*v->m_type)) {
                            kind *= 2;
                        }
                        avail_mem_loc += kind * total_array_size;
                    }
                }
            }
        }
    }

    bool isRefVar(ASR::Variable_t* v) {
        return (v->m_intent == ASRUtils::intent_out ||
                v->m_intent == ASRUtils::intent_inout ||
                v->m_intent == ASRUtils::intent_unspecified);
    }

    void emit_function_prototype(const ASR::Function_t &x) {
        SymbolFuncInfo s;
        s.needs_declaration = true;
        s.intrinsic_function = false;
        s.index = 0;
        s.no_of_params = 0;
        s.return_var = nullptr;

        std::vector<wasm::var_type> params, results;

        s.referenced_vars.reserve(m_al, x.n_args);
        for (size_t i = 0; i < x.n_args; i++) {
            ASR::Variable_t *arg = ASRUtils::EXPR2VAR(x.m_args[i]);
            LCOMPILERS_ASSERT(ASRUtils::is_arg_dummy(arg->m_intent));

            get_var_type(arg, params);
            m_var_idx_map[get_hash((ASR::asr_t *)arg)] = s.no_of_params++;

            if (isRefVar(arg)) {
                s.referenced_vars.push_back(m_al, arg);
            }
        }

        if (x.m_return_var) {  // It is a function
            s.return_var = ASRUtils::EXPR2VAR(x.m_return_var);
            get_var_type(s.return_var, results);
        } else {  // It is a subroutine
            for (size_t i = 0; i < x.n_args; i++) {
                ASR::Variable_t *arg = ASRUtils::EXPR2VAR(x.m_args[i]);
                if (isRefVar(arg)) {
                    get_var_type(arg, results);
                }
            }
        }

        s.index = m_wa.emit_func_type(params, results);
        m_func_name_idx_map[get_hash((ASR::asr_t *)&x)] = s;
    }

    template <typename T>
    void visit_BlockStatements(const T& x) {
        for (size_t i = 0; i < x.n_body; i++) {
            if (ASR::is_a<ASR::BlockCall_t>(*x.m_body[i])) {
                this->visit_stmt(*x.m_body[i]);
            }
        }
    }

    void emit_function_body(const ASR::Function_t &x) {
        LCOMPILERS_ASSERT(m_func_name_idx_map.find(get_hash((ASR::asr_t *)&x)) !=
                        m_func_name_idx_map.end());
        reject_host_frames(x.m_symtab);

        cur_sym_info = m_func_name_idx_map[get_hash((ASR::asr_t *)&x)];

        {
            local_vars.clear();
            is_local_vars_only = true;

            get_local_vars(x.m_symtab);
            visit_BlockStatements(x);
            get_loop_locals(x.m_body, x.n_body);

            is_local_vars_only = false;
        }

        m_wa.emit_func_body(cur_sym_info.index, x.m_name, local_vars, [&](){
            initialize_local_vars(x.m_symtab);
            for (size_t i = 0; i < x.n_body; i++) {
                this->visit_stmt(*x.m_body[i]);
            }
            if (strcmp(x.m_name, "_start") == 0) {
                m_wa.emit_i32_const(0 /* zero exit code */);
                m_wa.emit_call(m_import_func_idx_map[proc_exit]);
            }
            if (x.n_body == 0 || !ASR::is_a<ASR::Return_t>(*x.m_body[x.n_body - 1])) {
                handle_return();
            }
        });
    }

    bool is_unsupported_function(const ASR::Function_t &x) {
        if (strcmp(x.m_name, "_start") == 0) return false;

         if (ASRUtils::get_FunctionType(x)->m_abi == ASR::abiType::BindJS) {
            return true;
         }

        if (ASRUtils::get_FunctionType(x)->m_abi == ASR::abiType::BindC) {
            // Skip C Intrinsic Functions
            return true;
        }
        for (size_t i = 0; i < x.n_body; i++) {
            if (x.m_body[i]->type == ASR::stmtType::SubroutineCall) {
                auto sub_call = (const ASR::SubroutineCall_t &)(*x.m_body[i]);
                ASR::Function_t *s = ASR::down_cast<ASR::Function_t>(
                    ASRUtils::symbol_get_past_external(sub_call.m_name));
                if (ASRUtils::get_FunctionType(s)->m_abi == ASR::abiType::BindC &&
                    ASRUtils::is_intrinsic_function2(s)) {
                    // Skip functions that call into C Intrinsic Functions
                    return true;
                }
            }
        }
        return false;
    }

    // True if `x` is an interface body for an external procedure, rather
    // than for a dummy procedure, a separate module procedure or a bind(c)
    // procedure.
    bool is_external_procedure_interface(const ASR::Function_t &x) {
        ASR::FunctionType_t *type = ASRUtils::get_FunctionType(x);
        if (type->m_deftype != ASR::deftypeType::Interface || type->m_module ||
                type->m_abi != ASR::abiType::Source) {
            return false;
        }
        SymbolTable *parent = x.m_symtab->parent;
        if (parent->asr_owner && ASR::is_a<ASR::symbol_t>(*parent->asr_owner)) {
            ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(parent->asr_owner);
            if (ASR::is_a<ASR::Function_t>(*owner) && ASRUtils::is_dummy_argument(
                    *ASR::down_cast<ASR::Function_t>(owner), &x.base)) {
                return false;
            }
        }
        return true;
    }

    // A WASM module is not linked with other objects, so the external
    // procedure that an interface body declares has to be the external
    // procedure of that name defined in this translation unit. It is
    // called instead, and no function is emitted for the interface body.
    ASR::Function_t *get_external_procedure_definition(const ASR::Function_t &x) {
        // A specific procedure named like its generic interface is stored
        // under a disambiguated name; the procedure's name is the link name.
        ASR::symbol_t *def = ASRUtils::get_tu_symtab(x.m_symtab)->get_symbol(
            ASRUtils::strip_genericprocedure_suffix(x.m_name));
        if (def == nullptr || !ASR::is_a<ASR::Function_t>(*def)) {
            return nullptr;
        }
        ASR::Function_t *def_fn = ASR::down_cast<ASR::Function_t>(def);
        if (ASRUtils::get_FunctionType(def_fn)->m_deftype !=
                ASR::deftypeType::Implementation) {
            return nullptr;
        }
        return def_fn;
    }

    ASR::Function_t *get_called_function(ASR::symbol_t *name, const Location &loc) {
        ASR::Function_t *fn = ASR::down_cast<ASR::Function_t>(
            ASRUtils::symbol_get_past_external(name));
        if (!is_external_procedure_interface(*fn)) {
            return fn;
        }
        ASR::Function_t *def = get_external_procedure_definition(*fn);
        if (def == nullptr) {
            throw CodeGenError("the external procedure '" +
                ASRUtils::strip_genericprocedure_suffix(fn->m_name) +
                "' is not defined in this file; the WASM backend does not "
                "support calling an external procedure defined elsewhere", loc);
        }
        return def;
    }

    void visit_Function(const ASR::Function_t &x) {
        if (ASRUtils::is_bare_implicit_interface(x)) {
            return;
        }
        if (ASRUtils::is_abstract_interface(x)) {
            return;
        }
        if (is_external_procedure_interface(x)) {
            return;
        }
        declare_all_functions(*x.m_symtab);
        if (is_unsupported_function(x)) {
            return;
        }
        if (is_prototype_only) {
            emit_function_prototype(x);
            return;
        }
        emit_function_body(x);
    }

    void visit_BlockCall(const ASR::BlockCall_t &x) {
        LCOMPILERS_ASSERT(ASR::is_a<ASR::Block_t>(*x.m_m));
        ASR::Block_t* block = ASR::down_cast<ASR::Block_t>(x.m_m);
        if (is_local_vars_only) {
            get_local_vars(block->m_symtab);
            visit_BlockStatements(*block);
        } else {
            initialize_local_vars(block->m_symtab);
            // In a `block`, whose end an EXIT of the construct goes to.
            m_wa.emit_block([&]() {
                construct_frames.push_back({block->m_name, false,
                    m_wa.nest_lvl, -1});
                for (size_t i = 0; i < block->n_body; i++) {
                    this->visit_stmt(*block->m_body[i]);
                }
                construct_frames.pop_back();
            });
        }
    }

    uint32_t emit_memory_store(ASR::ttype_t* type, ASR::expr_t* expr) {
        auto ttype = ASRUtils::type_get_past_array(type);
        auto kind = ASRUtils::extract_kind_from_ttype_t(ttype);
        switch (ttype->type) {
            case ASR::ttypeType::Integer: {
                switch (kind) {
                    case 4:
                        m_wa.emit_i32_store(wasm::mem_align::b8, 0);
                        break;
                    case 8:
                        m_wa.emit_i64_store(wasm::mem_align::b8, 0);
                        break;
                    default:
                        throw CodeGenError(
                            "MemoryStore: Unsupported Integer kind");
                }
                break;
            }
            case ASR::ttypeType::Real: {
                switch (kind) {
                    case 4:
                        m_wa.emit_f32_store(wasm::mem_align::b8, 0);
                        break;
                    case 8:
                        m_wa.emit_f64_store(wasm::mem_align::b8, 0);
                        break;
                    default:
                        throw CodeGenError(
                            "MemoryStore: Unsupported Real kind");
                }
                break;
            }
            case ASR::ttypeType::Logical: {
                switch (kind) {
                    case 4:
                        m_wa.emit_i32_store(wasm::mem_align::b8, 0);
                        break;
                    default:
                        throw CodeGenError(
                            "MemoryStore: Unsupported Logical kind");
                }
                break;
            }
            case ASR::ttypeType::String: {
                switch (kind) {
                    case 4:
                        m_wa.emit_i32_store(wasm::mem_align::b8, 0);
                        break;
                    case 8:
                        m_wa.emit_i64_store(wasm::mem_align::b8, 0);
                        break;
                    default:
                        throw CodeGenError(
                            "MemoryStore: Unsupported String kind");
                }
                break;
            }
            case ASR::ttypeType::Complex: {
                switch (kind) {
                    case 4:
                        m_wa.emit_global_set(m_compiler_globals[tmp_reg_f32]); // complex part
                        m_wa.emit_global_set(m_compiler_globals[tmp_reg2_f32]); // real part
                        m_wa.emit_global_set(m_compiler_globals[tmp_reg_i32]); // location

                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]); // location
                        m_wa.emit_global_get(m_compiler_globals[tmp_reg2_f32]); // real part
                        m_wa.emit_f32_store(wasm::mem_align::b8, 0);

                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]); // location
                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_f32]); // complex part
                        m_wa.emit_f32_store(wasm::mem_align::b8, kind);
                        break;
                    case 8:
                        m_wa.emit_global_set(m_compiler_globals[tmp_reg_f64]); // complex part
                        m_wa.emit_global_set(m_compiler_globals[tmp_reg2_f64]); // real part
                        m_wa.emit_global_set(m_compiler_globals[tmp_reg_i32]); // location

                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]); // location
                        m_wa.emit_global_get(m_compiler_globals[tmp_reg2_f64]); // real part
                        m_wa.emit_f64_store(wasm::mem_align::b8, 0);

                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]); // location
                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_f64]); // complex part
                        m_wa.emit_f64_store(wasm::mem_align::b8, kind);
                        break;
                    default:
                        throw CodeGenError(
                            "MemoryStore: Unsupported Complex kind");
                }
                kind *= 2;
                break;
            }
            default: {
                throw CodeGenError("MemoryStore: Type " +
                                   ASRUtils::type_to_str_fortran_expr(ttype, expr) +
                                   " not yet supported");
            }
        }
        return kind;
    }

    uint32_t emit_memory_store(ASR::expr_t *v) {
        auto ttype = ASRUtils::type_get_past_array(ASRUtils::expr_type(v));
        auto kind = ASRUtils::extract_kind_from_ttype_t(ttype);
        switch (ttype->type) {
            case ASR::ttypeType::Integer: {
                switch (kind) {
                    case 4:
                        m_wa.emit_i32_store(wasm::mem_align::b8, 0);
                        break;
                    case 8:
                        m_wa.emit_i64_store(wasm::mem_align::b8, 0);
                        break;
                    default:
                        throw CodeGenError(
                            "MemoryStore: Unsupported Integer kind");
                }
                break;
            }
            case ASR::ttypeType::Real: {
                switch (kind) {
                    case 4:
                        m_wa.emit_f32_store(wasm::mem_align::b8, 0);
                        break;
                    case 8:
                        m_wa.emit_f64_store(wasm::mem_align::b8, 0);
                        break;
                    default:
                        throw CodeGenError(
                            "MemoryStore: Unsupported Real kind");
                }
                break;
            }
            case ASR::ttypeType::Logical: {
                switch (kind) {
                    case 4:
                        m_wa.emit_i32_store(wasm::mem_align::b8, 0);
                        break;
                    default:
                        throw CodeGenError(
                            "MemoryStore: Unsupported Logical kind");
                }
                break;
            }
            case ASR::ttypeType::String: {
                switch (kind) {
                    case 4:
                        m_wa.emit_i32_store(wasm::mem_align::b8, 0);
                        break;
                    case 8:
                        m_wa.emit_i64_store(wasm::mem_align::b8, 0);
                        break;
                    default:
                        throw CodeGenError(
                            "MemoryStore: Unsupported String kind");
                }
                break;
            }
            case ASR::ttypeType::Complex: {
                switch (kind) {
                    case 4:
                        m_wa.emit_global_set(m_compiler_globals[tmp_reg_f32]); // complex part
                        m_wa.emit_global_set(m_compiler_globals[tmp_reg2_f32]); // real part
                        m_wa.emit_global_set(m_compiler_globals[tmp_reg_i32]); // location

                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]); // location
                        m_wa.emit_global_get(m_compiler_globals[tmp_reg2_f32]); // real part
                        m_wa.emit_f32_store(wasm::mem_align::b8, 0);

                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]); // location
                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_f32]); // complex part
                        m_wa.emit_f32_store(wasm::mem_align::b8, kind);
                        break;
                    case 8:
                        m_wa.emit_global_set(m_compiler_globals[tmp_reg_f64]); // complex part
                        m_wa.emit_global_set(m_compiler_globals[tmp_reg2_f64]); // real part
                        m_wa.emit_global_set(m_compiler_globals[tmp_reg_i32]); // location

                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]); // location
                        m_wa.emit_global_get(m_compiler_globals[tmp_reg2_f64]); // real part
                        m_wa.emit_f64_store(wasm::mem_align::b8, 0);

                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]); // location
                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_f64]); // complex part
                        m_wa.emit_f64_store(wasm::mem_align::b8, kind);
                        break;
                    default:
                        throw CodeGenError(
                            "MemoryStore: Unsupported Complex kind");
                }
                kind *= 2;
                break;
            }
            default: {
                throw CodeGenError("MemoryStore: Type " +
                                   ASRUtils::type_to_str_fortran_expr(ttype, v) +
                                   " not yet supported");
            }
        }
        return kind;
    }

    void emit_memory_load(ASR::expr_t *v) {
        auto ttype = ASRUtils::type_get_past_array(ASRUtils::expr_type(v));
        auto kind = ASRUtils::extract_kind_from_ttype_t(ttype);
        switch (ttype->type) {
            case ASR::ttypeType::Integer: {
                switch (kind) {
                    case 4:
                        m_wa.emit_i32_load(wasm::mem_align::b8, 0);
                        break;
                    case 8:
                        m_wa.emit_i64_load(wasm::mem_align::b8, 0);
                        break;
                    default:
                        throw CodeGenError(
                            "MemoryLoad: Unsupported Integer kind");
                }
                break;
            }
            case ASR::ttypeType::Real: {
                switch (kind) {
                    case 4:
                        m_wa.emit_f32_load(wasm::mem_align::b8, 0);
                        break;
                    case 8:
                        m_wa.emit_f64_load(wasm::mem_align::b8, 0);
                        break;
                    default:
                        throw CodeGenError("MemoryLoad: Unsupported Real kind");
                }
                break;
            }
            case ASR::ttypeType::Logical: {
                switch (kind) {
                    case 4:
                        m_wa.emit_i32_load(wasm::mem_align::b8, 0);
                        break;
                    default:
                        throw CodeGenError(
                            "MemoryLoad: Unsupported Logical kind");
                }
                break;
            }
            case ASR::ttypeType::String: {
                switch (kind) {
                    case 4:
                        m_wa.emit_i32_load(wasm::mem_align::b8, 0);
                        break;
                    case 8:
                        m_wa.emit_i64_load(wasm::mem_align::b8, 0);
                        break;
                    default:
                        throw CodeGenError(
                            "MemoryLoad: Unsupported String kind");
                }
                break;
            }
            case ASR::ttypeType::Complex: {
                m_wa.emit_global_set(m_compiler_globals[tmp_reg_i32]); // location
                switch (kind) {
                    case 4:
                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]); // location
                        m_wa.emit_f32_load(wasm::mem_align::b8, 0); // real part

                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]); // location
                        m_wa.emit_f32_load(wasm::mem_align::b8, kind); // complex part
                        break;
                    case 8:
                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]); // location
                        m_wa.emit_f64_load(wasm::mem_align::b8, 0); // real part

                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]); // location
                        m_wa.emit_f64_load(wasm::mem_align::b8, kind); // complex part
                        break;
                    default:
                        throw CodeGenError(
                            "MemoryLoad: Unsupported Complex kind");
                }
                break;
            }
            default: {
                throw CodeGenError("MemoryLoad: Type " +
                                   ASRUtils::type_to_str_fortran_expr(ttype, v) +
                                   " not yet supported");
            }
        }
    }

    void visit_Assignment(const ASR::Assignment_t &x) {
        // this->visit_expr(*x.m_target);
        if (ASR::is_a<ASR::Var_t>(*x.m_target)) {
            this->visit_expr(*x.m_value);
            ASR::Variable_t *asr_target = ASRUtils::EXPR2VAR(x.m_target);
            emit_var_set(asr_target);
        } else if (ASR::is_a<ASR::ArrayItem_t>(*x.m_target)) {
            emit_array_item_address_onto_stack(
                *(ASR::down_cast<ASR::ArrayItem_t>(x.m_target)));
            this->visit_expr(*x.m_value);
            emit_memory_store(x.m_value);
        } else if (ASR::is_a<ASR::ComplexRe_t>(*x.m_target) ||
                ASR::is_a<ASR::ComplexIm_t>(*x.m_target)) {
            emit_complex_part_assignment(x);
        } else if (ASR::is_a<ASR::StringSection_t>(*x.m_target)) {
            emit_string_section_assignment(x);
        } else {
            LCOMPILERS_ASSERT(false)
        }
    }

    void emit_i32_expr(const ASR::expr_t &expr) {
        this->visit_expr(expr);
        int kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(&expr));
        if (kind == 8) {
            m_wa.emit_i32_wrap_i64();
        } else if (kind != 4) {
            throw CodeGenError("Integers of kind 4 and 8 only supported", expr.base.loc);
        }
    }

    void emit_string_section_assignment(const ASR::Assignment_t &x) {
        ASR::StringSection_t *s = ASR::down_cast<ASR::StringSection_t>(x.m_target);
        int dst_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(s->m_arg));
        int src_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(x.m_value));
        if (dst_kind != 1 || src_kind != 1) {
            throw CodeGenError("character(kind=" +
                std::to_string(dst_kind != 1 ? dst_kind : src_kind) +
                ") is not supported by the WASM backend, only kind 1 is",
                x.base.base.loc);
        }
        if (s->m_step != nullptr) {
            ASR::expr_t *step_val = ASRUtils::expr_value(s->m_step);
            if (!step_val || !ASR::is_a<ASR::IntegerConstant_t>(*step_val) ||
                    ASR::down_cast<ASR::IntegerConstant_t>(step_val)->m_n != 1) {
                throw CodeGenError("non-unit step in string section assignment is not "
                    "supported by the WASM backend", s->m_step->base.loc);
            }
        }
        INCLUDE_RUNTIME_FUNC(string_section_assign);
        this->visit_expr(*s->m_arg);
        if (s->m_start != nullptr) {
            emit_i32_expr(*s->m_start);
        } else {
            m_wa.emit_i32_const(1);
        }
        if (s->m_end != nullptr) {
            emit_i32_expr(*s->m_end);
        } else {
            this->visit_expr(*s->m_arg);
            m_wa.emit_i32_load(wasm::mem_align::b8, 4);
        }
        this->visit_expr(*x.m_value);
        m_wa.emit_call(m_rt_func_used_idx[string_section_assign]);
    }

    void visit_Allocate(const ASR::Allocate_t &x) {
        if (x.m_stat || x.m_errmsg || x.m_source) {
            throw CodeGenError("allocate with stat/errmsg/source is not supported "
                "by the WASM backend", x.base.base.loc);
        }
        for (size_t i = 0; i < x.n_args; i++) {
            const ASR::alloc_arg_t &arg = x.m_args[i];
            ASR::ttype_t *t = ASRUtils::expr_type(arg.m_a);
            if (!ASR::is_a<ASR::Var_t>(*arg.m_a) ||
                    !ASRUtils::is_character(*t) ||
                    ASRUtils::is_array(t) ||
                    arg.n_dims > 0 ||
                    arg.m_len_expr == nullptr) {
                throw CodeGenError("allocate is only supported for scalar "
                    "character(kind=1) in the WASM backend", arg.loc);
            }
            int kind = ASRUtils::extract_kind_from_ttype_t(t);
            if (kind != 1) {
                throw CodeGenError("character(kind=" + std::to_string(kind) +
                    ") is not supported by the WASM backend, only kind 1 is",
                    arg.loc);
            }
            INCLUDE_RUNTIME_FUNC(string_alloc);
            emit_i32_expr(*arg.m_len_expr);
            m_wa.emit_call(m_rt_func_used_idx[string_alloc]);
            emit_var_set(ASRUtils::EXPR2VAR(arg.m_a));
        }
    }

    // `z%re = y` or `z%im = y`: y is evaluated before the other part is read
    void emit_complex_part_assignment(const ASR::Assignment_t &x) {
        bool is_re = ASR::is_a<ASR::ComplexRe_t>(*x.m_target);
        ASR::expr_t* arg = is_re
            ? ASR::down_cast<ASR::ComplexRe_t>(x.m_target)->m_arg
            : ASR::down_cast<ASR::ComplexIm_t>(x.m_target)->m_arg;
        int kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(arg));
        if (ASR::is_a<ASR::ArrayItem_t>(*arg)) {
            emit_array_item_address_onto_stack(*ASR::down_cast<ASR::ArrayItem_t>(arg));
            this->visit_expr(*x.m_value);
            uint32_t offset = is_re ? 0 : kind;
            if (kind == 4) {
                m_wa.emit_f32_store(wasm::mem_align::b8, offset);
            } else {
                m_wa.emit_f64_store(wasm::mem_align::b8, offset);
            }
            return;
        }
        if (!ASR::is_a<ASR::Var_t>(*arg)) {
            throw CodeGenError("assignment to a part of this complex expression "
                "is not supported yet");
        }
        uint32_t tmp_reg = m_compiler_globals[(kind == 4) ? tmp_reg_f32 : tmp_reg_f64];
        this->visit_expr(*x.m_value);
        if (is_re) {
            // y, re, im -> y, im
            this->visit_expr(*arg);
            m_wa.emit_global_set(tmp_reg);
            m_wa.emit_drop();
            m_wa.emit_global_get(tmp_reg);
        } else {
            // y -> re, y
            m_wa.emit_global_set(tmp_reg);
            this->visit_expr(*arg);
            m_wa.emit_drop();
            m_wa.emit_global_get(tmp_reg);
        }
        emit_var_set(ASRUtils::EXPR2VAR(arg));
    }

    void visit_IntegerBinOp(const ASR::IntegerBinOp_t &x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        this->visit_expr(*x.m_left);
        this->visit_expr(*x.m_right);
        LCOMPILERS_ASSERT(ASR::is_a<ASR::Integer_t>(*ASRUtils::extract_type(x.m_type)));
        ASR::Integer_t *i = ASR::down_cast<ASR::Integer_t>(ASRUtils::extract_type(x.m_type));
        if (i->m_kind == 4) {
            switch (x.m_op) {
                case ASR::binopType::Add: {
                    m_wa.emit_i32_add();
                    break;
                };
                case ASR::binopType::Sub: {
                    m_wa.emit_i32_sub();
                    break;
                };
                case ASR::binopType::Mul: {
                    m_wa.emit_i32_mul();
                    break;
                };
                case ASR::binopType::Div: {
                    m_wa.emit_i32_div_s();
                    break;
                };
                case ASR::binopType::Pow: {
                    ASR::expr_t *val = ASRUtils::expr_value(x.m_right);
                    if (ASR::is_a<ASR::IntegerConstant_t>(*val)) {
                        ASR::IntegerConstant_t *c =
                            ASR::down_cast<ASR::IntegerConstant_t>(val);
                        if (c->m_n == 2) {
                            // drop the last stack item in the wasm stack
                            m_wa.emit_drop();
                            this->visit_expr(*x.m_left);
                            m_wa.emit_i32_mul();
                        } else {
                            throw CodeGenError(
                                "IntegerBinop kind 4: only x**2 implemented so "
                                "far for powers");
                        }
                    } else {
                        throw CodeGenError(
                            "IntegerBinop kind 4: only x**2 implemented so far "
                            "for powers");
                    }
                    break;
                };
                case ASR::binopType::BitAnd: {
                    m_wa.emit_i32_and();
                    break;
                };
                case ASR::binopType::BitOr: {
                    m_wa.emit_i32_or();
                    break;
                };
                case ASR::binopType::BitXor: {
                    m_wa.emit_i32_xor();
                    break;
                };
                case ASR::binopType::BitLShift: {
                    m_wa.emit_i32_shl();
                    break;
                };
                case ASR::binopType::BitRShift:
                case ASR::binopType::LBitRShift: {
                    m_wa.emit_i32_shr_s();
                    break;
                };
                default: {
                    throw CodeGenError(
                        "ICE IntegerBinop kind 4: unknown operation");
                }
            }
        } else if (i->m_kind == 8) {
            switch (x.m_op) {
                case ASR::binopType::Add: {
                    m_wa.emit_i64_add();
                    break;
                };
                case ASR::binopType::Sub: {
                    m_wa.emit_i64_sub();
                    break;
                };
                case ASR::binopType::Mul: {
                    m_wa.emit_i64_mul();
                    break;
                };
                case ASR::binopType::Div: {
                    m_wa.emit_i64_div_s();
                    break;
                };
                case ASR::binopType::Pow: {
                    ASR::expr_t *val = ASRUtils::expr_value(x.m_right);
                    if (ASR::is_a<ASR::IntegerConstant_t>(*val)) {
                        ASR::IntegerConstant_t *c =
                            ASR::down_cast<ASR::IntegerConstant_t>(val);
                        if (c->m_n == 2) {
                            // drop the last stack item in the wasm stack
                            m_wa.emit_drop();
                            this->visit_expr(*x.m_left);
                            m_wa.emit_i64_mul();
                        } else {
                            throw CodeGenError(
                                "IntegerBinop kind 8: only x**2 implemented so "
                                "far for powers");
                        }
                    } else {
                        throw CodeGenError(
                            "IntegerBinop kind 8: only x**2 implemented so far "
                            "for powers");
                    }
                    break;
                };
                case ASR::binopType::BitAnd: {
                    m_wa.emit_i64_and();
                    break;
                };
                case ASR::binopType::BitOr: {
                    m_wa.emit_i64_or();
                    break;
                };
                case ASR::binopType::BitXor: {
                    m_wa.emit_i64_xor();
                    break;
                };
                case ASR::binopType::BitLShift: {
                    m_wa.emit_i64_shl();
                    break;
                };
                case ASR::binopType::BitRShift:
                case ASR::binopType::LBitRShift: {
                    m_wa.emit_i64_shr_s();
                    break;
                };
                default: {
                    throw CodeGenError(
                        "ICE IntegerBinop kind 8: unknown operation");
                }
            }
        } else {
            throw CodeGenError("IntegerBinop: Integer kind not supported");
        }
    }

    void visit_IntegerBitNot(const ASR::IntegerBitNot_t &x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        this->visit_expr(*x.m_arg);
        ASR::Integer_t *i = ASR::down_cast<ASR::Integer_t>(x.m_type);
        // there is no direct bit-invert inst in wasm,
        // so xor-ing with -1 (sequence of 32/64 1s)
        if(i->m_kind == 4){
            m_wa.emit_i32_const(-1);
            m_wa.emit_i32_xor();
        }
        else if(i->m_kind == 8){
            m_wa.emit_i64_const(-1LL);
            m_wa.emit_i64_xor();
        }
        else{
            throw CodeGenError("IntegerBitNot: Only kind 4 and 8 supported");
        }
    }

    void visit_RealCopySign(const ASR::RealCopySign_t& x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        this->visit_expr(*x.m_target);
        this->visit_expr(*x.m_source);

        int kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        if (kind == 4) {
            m_wa.emit_f32_copysign();
        } else if (kind == 8) {
            m_wa.emit_f64_copysign();
        } else {
            throw CodeGenError("visit_RealCopySign: Only kind 4 and 8 reals supported");
        }
    }

    void visit_RealBinOp(const ASR::RealBinOp_t &x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        this->visit_expr(*x.m_left);
        this->visit_expr(*x.m_right);
        LCOMPILERS_ASSERT(ASR::is_a<ASR::Real_t>(*ASRUtils::extract_type(x.m_type)));
        ASR::Real_t *f = ASR::down_cast<ASR::Real_t>(ASRUtils::extract_type(x.m_type));
        if (f->m_kind == 4) {
            switch (x.m_op) {
                case ASR::binopType::Add: {
                    m_wa.emit_f32_add();
                    break;
                };
                case ASR::binopType::Sub: {
                    m_wa.emit_f32_sub();
                    break;
                };
                case ASR::binopType::Mul: {
                    m_wa.emit_f32_mul();
                    break;
                };
                case ASR::binopType::Div: {
                    m_wa.emit_f32_div();
                    break;
                };
                case ASR::binopType::Pow: {
                    ASR::expr_t *val = ASRUtils::expr_value(x.m_right);
                    if (ASR::is_a<ASR::RealConstant_t>(*val)) {
                        ASR::RealConstant_t *c =
                            ASR::down_cast<ASR::RealConstant_t>(val);
                        if (c->m_r == 2.0) {
                            // drop the last stack item in the wasm stack
                            m_wa.emit_drop();
                            this->visit_expr(*x.m_left);
                            m_wa.emit_f32_mul();
                        } else {
                            throw CodeGenError(
                                "RealBinop: only x**2 implemented so far for "
                                "powers");
                        }
                    } else if(ASR::is_a<ASR::IntegerConstant_t>(*val)) {
                        ASR::IntegerConstant_t *c =
                            ASR::down_cast<ASR::IntegerConstant_t>(val);
                        if (c->m_n == 2) {
                            // drop the last stack item in the wasm stack
                            m_wa.emit_drop();
                            this->visit_expr(*x.m_left);
                            m_wa.emit_f32_mul();
                        } else {
                            throw CodeGenError(
                                "RealBinop: only x**2 implemented so far for "
                                "powers");
                        }
                    } else {
                        throw CodeGenError(
                            "RealBinop: Only exponent of type [Integer, Real] are supported"
                            "for ** operator.");
                    }
                    break;
                };
                default: {
                    throw CodeGenError(
                        "ICE RealBinop kind 4: unknown operation");
                }
            }
        } else if (f->m_kind == 8) {
            switch (x.m_op) {
                case ASR::binopType::Add: {
                    m_wa.emit_f64_add();
                    break;
                };
                case ASR::binopType::Sub: {
                    m_wa.emit_f64_sub();
                    break;
                };
                case ASR::binopType::Mul: {
                    m_wa.emit_f64_mul();
                    break;
                };
                case ASR::binopType::Div: {
                    m_wa.emit_f64_div();
                    break;
                };
                case ASR::binopType::Pow: {
                    ASR::expr_t *val = ASRUtils::expr_value(x.m_right);
                    if (ASR::is_a<ASR::RealConstant_t>(*val)) {
                        ASR::RealConstant_t *c =
                            ASR::down_cast<ASR::RealConstant_t>(val);
                        if (c->m_r == 2.0) {
                            // drop the last stack item in the wasm stack
                            m_wa.emit_drop();
                            this->visit_expr(*x.m_left);
                            m_wa.emit_f64_mul();
                        } else {
                            throw CodeGenError(
                                "RealBinop: only x**2 implemented so far for "
                                "powers");
                        }
                    } else if(ASR::is_a<ASR::IntegerConstant_t>(*val)) {
                        ASR::IntegerConstant_t *c =
                            ASR::down_cast<ASR::IntegerConstant_t>(val);
                        if (c->m_n == 2) {
                            // drop the last stack item in the wasm stack
                            m_wa.emit_drop();
                            this->visit_expr(*x.m_left);
                            m_wa.emit_f64_mul();
                        } else {
                            throw CodeGenError(
                                "RealBinop: only x**2 implemented so far for "
                                "powers");
                        }
                    } else {
                        throw CodeGenError(
                            "RealBinop: Only exponent of type [Integer, Real] are supported"
                            "for ** operator.");
                    }
                    break;
                };
                default: {
                    throw CodeGenError("ICE RealBinop: unknown operation");
                }
            }
        } else {
            throw CodeGenError("RealBinop: Real kind not supported");
        }
    }

    void visit_ComplexBinOp(const ASR::ComplexBinOp_t &x) {
        if (x.m_value) {
            this->visit_expr(*x.m_value);
            return;
        }
        this->visit_expr(*x.m_left);
        this->visit_expr(*x.m_right);
        LCOMPILERS_ASSERT(ASR::is_a<ASR::Complex_t>(*ASRUtils::extract_type(x.m_type)));
        int a_kind = checked_integer_cast<int>(ASR::down_cast<ASR::Complex_t>(ASRUtils::extract_type(x.m_type))->m_kind);
        switch (x.m_op) {
            case ASR::binopType::Add: {
                if (a_kind == 4) {
                    INCLUDE_RUNTIME_FUNC(add_c32);
                    m_wa.emit_call(m_rt_func_used_idx[add_c32]);
                } else {
                    INCLUDE_RUNTIME_FUNC(add_c64);
                    m_wa.emit_call(m_rt_func_used_idx[add_c64]);
                }
                break;
            };
            case ASR::binopType::Sub: {
                if (a_kind == 4) {
                    INCLUDE_RUNTIME_FUNC(sub_c32);
                    m_wa.emit_call(m_rt_func_used_idx[sub_c32]);
                } else {
                    INCLUDE_RUNTIME_FUNC(sub_c64);
                    m_wa.emit_call(m_rt_func_used_idx[sub_c64]);
                }
                break;
            };
            case ASR::binopType::Mul: {
                if (a_kind == 4) {
                    INCLUDE_RUNTIME_FUNC(mul_c32);
                    m_wa.emit_call(m_rt_func_used_idx[mul_c32]);
                } else {
                    INCLUDE_RUNTIME_FUNC(mul_c64);
                    m_wa.emit_call(m_rt_func_used_idx[mul_c64]);
                }
                break;
            };
            default: {
                throw CodeGenError("ComplexBinOp: Binary operator '" + ASRUtils::binop_to_str_python(x.m_op) + "' not supported",
                    x.base.base.loc);
            }
        }
    }

    void visit_Parenthesis(const ASR::Parenthesis_t &x) {
        this->visit_expr(*x.m_arg);
    }

    void visit_IntegerUnaryMinus(const ASR::IntegerUnaryMinus_t &x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        LCOMPILERS_ASSERT(ASR::is_a<ASR::Integer_t>(*ASRUtils::extract_type(x.m_type)));
        ASR::Integer_t *i = ASR::down_cast<ASR::Integer_t>(ASRUtils::extract_type(x.m_type));
        // there seems no direct unary-minus inst in wasm, so subtracting from 0
        if (i->m_kind == 4) {
            m_wa.emit_i32_const(0);
            this->visit_expr(*x.m_arg);
            m_wa.emit_i32_sub();
        } else if (i->m_kind == 8) {
            m_wa.emit_i64_const(0LL);
            this->visit_expr(*x.m_arg);
            m_wa.emit_i64_sub();
        } else {
            throw CodeGenError(
                "IntegerUnaryMinus: Only kind 4 and 8 supported");
        }
    }

    void visit_RealUnaryMinus(const ASR::RealUnaryMinus_t &x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        LCOMPILERS_ASSERT(ASR::is_a<ASR::Real_t>(*ASRUtils::extract_type(x.m_type)));
        ASR::Real_t *f = ASR::down_cast<ASR::Real_t>(ASRUtils::extract_type(x.m_type));
        if (f->m_kind == 4) {
            this->visit_expr(*x.m_arg);
            m_wa.emit_f32_neg();
        } else if (f->m_kind == 8) {
            this->visit_expr(*x.m_arg);
            m_wa.emit_f64_neg();
        } else {
            throw CodeGenError("RealUnaryMinus: Only kind 4 and 8 supported");
        }
    }

    void visit_ComplexUnaryMinus(const ASR::ComplexUnaryMinus_t &x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        LCOMPILERS_ASSERT(ASR::is_a<ASR::Complex_t>(*ASRUtils::extract_type(x.m_type)));
        ASR::Complex_t *f = ASR::down_cast<ASR::Complex_t>(ASRUtils::extract_type(x.m_type));
        if (f->m_kind == 4) {
            this->visit_expr(*x.m_arg);
            m_wa.emit_f32_neg();
            m_wa.emit_global_set(m_compiler_globals[tmp_reg_f32]);
            m_wa.emit_f32_neg();
            m_wa.emit_global_get(m_compiler_globals[tmp_reg_f32]);
        } else if (f->m_kind == 8) {
            this->visit_expr(*x.m_arg);
            m_wa.emit_f64_neg();
            m_wa.emit_global_set(m_compiler_globals[tmp_reg_f64]);
            m_wa.emit_f64_neg();
            m_wa.emit_global_get(m_compiler_globals[tmp_reg_f64]);
        } else {
            throw CodeGenError("ComplexUnaryMinus: Only kind 4 and 8 supported");
        }
    }

    template <typename T>
    int get_kind_from_operands(const T &x) {
        ASR::ttype_t *left_ttype = ASRUtils::expr_type(x.m_left);
        int left_kind = ASRUtils::extract_kind_from_ttype_t(left_ttype);

        ASR::ttype_t *right_ttype = ASRUtils::expr_type(x.m_right);
        int right_kind = ASRUtils::extract_kind_from_ttype_t(right_ttype);

        if (left_kind != right_kind) {
            diag.codegen_error_label("Operand kinds do not match",
                                     {x.base.base.loc},
                                     "WASM Type Mismatch Error");
            throw CodeGenAbort();
        }

        return left_kind;
    }

    template <typename T>
    void handle_integer_compare(const T &x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        this->visit_expr(*x.m_left);
        this->visit_expr(*x.m_right);
        // int a_kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        int a_kind = get_kind_from_operands(x);
        if (a_kind == 4) {
            switch (x.m_op) {
                case (ASR::cmpopType::Eq): {
                    m_wa.emit_i32_eq();
                    break;
                }
                case (ASR::cmpopType::Gt): {
                    m_wa.emit_i32_gt_s();
                    break;
                }
                case (ASR::cmpopType::GtE): {
                    m_wa.emit_i32_ge_s();
                    break;
                }
                case (ASR::cmpopType::Lt): {
                    m_wa.emit_i32_lt_s();
                    break;
                }
                case (ASR::cmpopType::LtE): {
                    m_wa.emit_i32_le_s();
                    break;
                }
                case (ASR::cmpopType::NotEq): {
                    m_wa.emit_i32_ne();
                    break;
                }
                default:
                    throw CodeGenError(
                        "handle_integer_compare: Kind 4: Unhandled switch "
                        "case");
            }
        } else if (a_kind == 8) {
            switch (x.m_op) {
                case (ASR::cmpopType::Eq): {
                    m_wa.emit_i64_eq();
                    break;
                }
                case (ASR::cmpopType::Gt): {
                    m_wa.emit_i64_gt_s();
                    break;
                }
                case (ASR::cmpopType::GtE): {
                    m_wa.emit_i64_ge_s();
                    break;
                }
                case (ASR::cmpopType::Lt): {
                    m_wa.emit_i64_lt_s();
                    break;
                }
                case (ASR::cmpopType::LtE): {
                    m_wa.emit_i64_le_s();
                    break;
                }
                case (ASR::cmpopType::NotEq): {
                    m_wa.emit_i64_ne();
                    break;
                }
                default:
                    throw CodeGenError(
                        "handle_integer_compare: Kind 8: Unhandled switch "
                        "case");
            }
        } else {
            throw CodeGenError("IntegerCompare: kind 4 and 8 supported only");
        }
    }

    void handle_real_compare(const ASR::RealCompare_t &x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        this->visit_expr(*x.m_left);
        this->visit_expr(*x.m_right);
        // int a_kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        int a_kind = get_kind_from_operands(x);
        if (a_kind == 4) {
            switch (x.m_op) {
                case (ASR::cmpopType::Eq): {
                    m_wa.emit_f32_eq();
                    break;
                }
                case (ASR::cmpopType::Gt): {
                    m_wa.emit_f32_gt();
                    break;
                }
                case (ASR::cmpopType::GtE): {
                    m_wa.emit_f32_ge();
                    break;
                }
                case (ASR::cmpopType::Lt): {
                    m_wa.emit_f32_lt();
                    break;
                }
                case (ASR::cmpopType::LtE): {
                    m_wa.emit_f32_le();
                    break;
                }
                case (ASR::cmpopType::NotEq): {
                    m_wa.emit_f32_ne();
                    break;
                }
                default:
                    throw CodeGenError(
                        "handle_real_compare: Kind 4: Unhandled switch case");
            }
        } else if (a_kind == 8) {
            switch (x.m_op) {
                case (ASR::cmpopType::Eq): {
                    m_wa.emit_f64_eq();
                    break;
                }
                case (ASR::cmpopType::Gt): {
                    m_wa.emit_f64_gt();
                    break;
                }
                case (ASR::cmpopType::GtE): {
                    m_wa.emit_f64_ge();
                    break;
                }
                case (ASR::cmpopType::Lt): {
                    m_wa.emit_f64_lt();
                    break;
                }
                case (ASR::cmpopType::LtE): {
                    m_wa.emit_f64_le();
                    break;
                }
                case (ASR::cmpopType::NotEq): {
                    m_wa.emit_f64_ne();
                    break;
                }
                default:
                    throw CodeGenError(
                        "handle_real_compare: Kind 8: Unhandled switch case");
            }
        } else {
            throw CodeGenError("RealCompare: kind 4 and 8 supported only");
        }
    }

    void handle_complex_compare(const ASR::ComplexCompare_t &x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        this->visit_expr(*x.m_left);
        this->visit_expr(*x.m_right);
        int a_kind = get_kind_from_operands(x);
        if (a_kind == 4) {
            INCLUDE_RUNTIME_FUNC(equal_c32);
            switch (x.m_op) {
                case (ASR::cmpopType::Eq): {
                    m_wa.emit_call(m_rt_func_used_idx[equal_c32]);
                    break;
                }
                case (ASR::cmpopType::NotEq): {
                    m_wa.emit_call(m_rt_func_used_idx[equal_c32]);
                    m_wa.emit_i32_const(1);
                    m_wa.emit_i32_xor();
                    break;
                }
                default:
                    throw CodeGenError(
                        "handle_complex_compare: Kind 4: Unhandled switch case");
            }
        } else if (a_kind == 8) {
            INCLUDE_RUNTIME_FUNC(equal_c64);
            switch (x.m_op) {
                case (ASR::cmpopType::Eq): {
                    m_wa.emit_call(m_rt_func_used_idx[equal_c64]);
                    break;
                }
                case (ASR::cmpopType::NotEq): {
                    m_wa.emit_call(m_rt_func_used_idx[equal_c64]);
                    m_wa.emit_i32_const(1);
                    m_wa.emit_i32_xor();
                    break;
                }
                default:
                    throw CodeGenError(
                        "handle_complex_compare: Kind 8: Unhandled switch case");
            }
        } else {
            throw CodeGenError("RealCompare: kind 4 and 8 supported only");
        }
    }

    void handle_string_compare(const ASR::StringCompare_t &x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        INCLUDE_RUNTIME_FUNC(string_cmp);
        this->visit_expr(*x.m_left);
        this->visit_expr(*x.m_right);
        m_wa.emit_call(m_rt_func_used_idx[string_cmp]);
        m_wa.emit_i32_const(0);
        switch (x.m_op) {
            case (ASR::cmpopType::Eq): {
                m_wa.emit_i32_eq();
                break;
            }
            case (ASR::cmpopType::Gt): {
                m_wa.emit_i32_gt_s();
                break;
            }
            case (ASR::cmpopType::GtE): {
                m_wa.emit_i32_ge_s();
                break;
            }
            case (ASR::cmpopType::Lt): {
                m_wa.emit_i32_lt_s();
                break;
            }
            case (ASR::cmpopType::LtE): {
                m_wa.emit_i32_le_s();
                break;
            }
            case (ASR::cmpopType::NotEq): {
                m_wa.emit_i32_ne();
                break;
            }
            default:
                throw CodeGenError(
                    "handle_string_compare: ICE: Unknown string comparison operator");
        }
    }

    void visit_IntegerCompare(const ASR::IntegerCompare_t &x) {
        handle_integer_compare(x);
    }

    void visit_RealCompare(const ASR::RealCompare_t &x) {
        handle_real_compare(x);
    }

    void visit_ComplexCompare(const ASR::ComplexCompare_t &x) {
        handle_complex_compare(x);
    }

    void visit_LogicalCompare(const ASR::LogicalCompare_t &x) {
        handle_integer_compare(x);
    }

    void visit_StringCompare(const ASR::StringCompare_t &x) {
        handle_string_compare(x);
    }

    void visit_StringLen(const ASR::StringLen_t & x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        this->visit_expr(*x.m_arg);
        m_wa.emit_i32_load(wasm::mem_align::b8, 4);
    }

    void visit_LogicalBinOp(const ASR::LogicalBinOp_t &x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        this->visit_expr(*x.m_left);
        this->visit_expr(*x.m_right);
        int a_kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        if (a_kind == 4) {
            switch (x.m_op) {
                case (ASR::logicalbinopType::And): {
                    m_wa.emit_i32_and();
                    break;
                }
                case (ASR::logicalbinopType::Or): {
                    m_wa.emit_i32_or();
                    break;
                }
                case ASR::logicalbinopType::Xor: {
                    m_wa.emit_i32_xor();
                    break;
                }
                case (ASR::logicalbinopType::NEqv): {
                    m_wa.emit_i32_xor();
                    break;
                }
                case (ASR::logicalbinopType::Eqv): {
                    m_wa.emit_i32_eq();
                    break;
                }
                default:
                    throw CodeGenError(
                        "LogicalBinOp: Kind 4: Unhandled switch case");
            }
        } else {
            throw CodeGenError("LogicalBinOp: kind 4 supported only");
        }
    }

    void visit_LogicalNot(const ASR::LogicalNot_t &x) {
        if (x.m_value) {
            this->visit_expr(*x.m_value);
            return;
        }
        this->visit_expr(*x.m_arg);
        int a_kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        if (a_kind == 4) {
            m_wa.emit_i32_eqz();
        } else if (a_kind == 8) {
            m_wa.emit_i64_eqz();
        } else {
            throw CodeGenError("LogicalNot: kind 4 and 8 supported only");
        }
    }

    void visit_Var(const ASR::Var_t &x) {
        const ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_v);
        auto v = ASR::down_cast<ASR::Variable_t>(s);
        ASR::ttype_t* ttype = ASRUtils::type_get_past_array(v->m_type);
        if (ASR::is_a<ASR::Allocatable_t>(*ttype) && ASRUtils::is_character(*ttype)) {
            ttype = ASRUtils::type_get_past_allocatable(ttype);
        }
        switch (ttype->type) {
            case ASR::ttypeType::Integer:
            case ASR::ttypeType::Logical:
            case ASR::ttypeType::Real:
            case ASR::ttypeType::String:
            case ASR::ttypeType::Complex: {
                emit_var_get(v);
                break;
            }
            default:
                throw CodeGenError(
                    "Only Integer, Float, Bool, String, Complex "
                    "variable types supported currently");
        }
    }

    void get_array_dims(const ASR::Variable_t &x, Vec<uint32_t> &dims) {
        ASR::dimension_t *m_dims;
        uint32_t n_dims =
            checked_integer_cast<uint32_t>(ASRUtils::extract_dimensions_from_ttype(x.m_type, m_dims));
        dims.reserve(m_al, n_dims);
        for (uint32_t i = 0; i < n_dims; i++) {
            ASR::expr_t *length_value =
                ASRUtils::expr_value(m_dims[i].m_length);
            uint64_t len_in_this_dim = -1;
            ASRUtils::extract_value(length_value, len_in_this_dim);
            dims.push_back(m_al, (uint32_t)len_in_this_dim);
        }
    }

    void emit_array_item_address_onto_stack(const ASR::ArrayItem_t &x) {
        this->visit_expr(*x.m_v);
        ASR::ttype_t *ttype = ASRUtils::expr_type(x.m_v);
        uint32_t kind = ASRUtils::extract_kind_from_ttype_t(ttype);
        ASR::dimension_t *m_dims;
        ASRUtils::extract_dimensions_from_ttype(ttype, m_dims);

        m_wa.emit_i32_const(0);
        for (uint32_t i = 0; i < x.n_args; i++) {
            if (x.m_args[i].m_right) {
                this->visit_expr(*x.m_args[i].m_right);
                this->visit_expr(*m_dims[i].m_start);
                m_wa.emit_i32_sub();
                size_t jmin, jmax;

                if (x.m_storage_format == ASR::arraystorageType::ColMajor) {
                    // Column-major order
                    jmin = 0;
                    jmax = i;
                } else {
                    // Row-major order
                    jmin = i + 1;
                    jmax = x.n_args;
                }

                for (size_t j = jmin; j < jmax; j++) {
                    this->visit_expr(*m_dims[j].m_length);
                    m_wa.emit_i32_mul();
                }

                m_wa.emit_i32_add();
            } else {
                diag.codegen_warning_label("/* FIXME right index */",
                                           {x.base.base.loc}, "");
            }
        }
        if (ASRUtils::is_complex(*ttype)) {
            kind *= 2;
        }
        m_wa.emit_i32_const(kind);
        m_wa.emit_i32_mul();
        m_wa.emit_i32_add();
    }

    void visit_ArrayItem(const ASR::ArrayItem_t &x) {
        emit_array_item_address_onto_stack(x);
        emit_memory_load(x.m_v);
    }

    void visit_ArraySize(const ASR::ArraySize_t &x) {
        if (x.m_value) {
            this->visit_expr(*x.m_value);
            return;
        }
        ASR::dimension_t *m_dims;
        int n_dims = checked_integer_cast<int>(ASRUtils::extract_dimensions_from_ttype(
            ASRUtils::expr_type(x.m_v), m_dims));
        if (x.m_dim) {
            int dim_idx = -1;
            ASRUtils::extract_value(ASRUtils::expr_value(x.m_dim), dim_idx);
            if (dim_idx == -1) {
                throw CodeGenError("Dimension index not available");
            }
            if (!m_dims[dim_idx - 1].m_length) {
                throw CodeGenError("Dimension length for index " +
                                   std::to_string(dim_idx) + " does not exist");
            }
            this->visit_expr(*(m_dims[dim_idx - 1].m_length));
        } else {
            if (!m_dims[0].m_length) {
                throw CodeGenError(
                    "Dimension length for index 0 does not exist");
            }
            this->visit_expr(*(m_dims[0].m_length));
            for (int i = 1; i < n_dims; i++) {
                this->visit_expr(*m_dims[i].m_length);
                m_wa.emit_i32_mul();
            }
        }

        int kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        if (kind == 8) {
            m_wa.emit_i64_extend_i32_s();
        }
    }

    void handle_return() {
        if (cur_sym_info.return_var) {
            emit_var_get(cur_sym_info.return_var);
        } else {
            for (auto return_var : cur_sym_info.referenced_vars) {
                emit_var_get(return_var);
            }
        }
        m_wa.emit_return();
    }

    void visit_Return(const ASR::Return_t & /* x */) { handle_return(); }

    void visit_IntegerConstant(const ASR::IntegerConstant_t &x) {
        int64_t val = x.m_n;
        int a_kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        switch (a_kind) {
            case 4: {
                m_wa.emit_i32_const(static_cast<int32_t>(val));
                break;
            }
            case 8: {
                m_wa.emit_i64_const(val);
                break;
            }
            default: {
                throw CodeGenError(
                    "Constant Integer: Only kind 4 and 8 supported");
            }
        }
    }

    void visit_RealConstant(const ASR::RealConstant_t &x) {
        double val = x.m_r;
        int a_kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        switch (a_kind) {
            case 4: {
                m_wa.emit_f32_const(static_cast<float>(val));
                break;
            }
            case 8: {
                m_wa.emit_f64_const(val);
                break;
            }
            default: {
                throw CodeGenError(
                    "Constant Real: Only kind 4 and 8 supported");
            }
        }
    }

    void visit_LogicalConstant(const ASR::LogicalConstant_t &x) {
        bool val = x.m_value;
        int a_kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        switch (a_kind) {
            case 4: {
                m_wa.emit_i32_const(val);
                break;
            }
            default: {
                throw CodeGenError("Constant Logical: Only kind 4 supported");
            }
        }
    }

    void visit_ComplexConstructor(const ASR::ComplexConstructor_t &x) {
        if (x.m_value) {
            this->visit_expr(*x.m_value);
            return;
        }
        this->visit_expr(*x.m_re);
        this->visit_expr(*x.m_im);
    }

    void visit_ComplexConstant(const ASR::ComplexConstant_t &x) {
        int a_kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        switch( a_kind ) {
            case 4: {
                m_wa.emit_f32_const(static_cast<float>(x.m_re));
                m_wa.emit_f32_const(static_cast<float>(x.m_im));
                break;
            }
            case 8: {
                m_wa.emit_f64_const(x.m_re);
                m_wa.emit_f64_const(x.m_im);
                break;
            }
            default: {
                throw CodeGenError("kind type is not supported");
            }
        }
    }

    std::string convert_int_to_bytes_string(uint32_t n) {
        uint8_t bytes[sizeof(n)];
        std::memcpy(&bytes, &n, sizeof(n));
        std::string result = "";
        for (size_t i = 0; i < sizeof(n); i++) {
            result += char(bytes[i]);
        }
        return result;
    }

    void align_str_by_4_bytes(std::string &s) {
        size_t n = s.length();
        if (n % 4 == 0) return;
        for (size_t i = 0; i < 4 - (n % 4); i++) {
            s += " ";
        }
    }

    void emit_string(std::string str) {
        if (m_string_to_iov_loc_map.find(str) != m_string_to_iov_loc_map.end()) {
            return;
        }

        // Todo: Add a check here if there is memory available to store the
        // given string

        m_string_to_iov_loc_map[str] = avail_mem_loc;

        uint32_t string_loc = avail_mem_loc + 8U /* IOV_SIZE */;
        std::string iov = convert_int_to_bytes_string(string_loc) + convert_int_to_bytes_string(checked_integer_cast<uint32_t>(str.length()));
        m_wa.emit_data_str(avail_mem_loc, iov);
        avail_mem_loc += checked_integer_cast<uint32_t>(iov.length());

        align_str_by_4_bytes(str);
        m_wa.emit_data_str(avail_mem_loc, str);
        avail_mem_loc += checked_integer_cast<uint32_t>(str.length());
    }

    void visit_StringConstant(const ASR::StringConstant_t &x) {
        emit_string(x.m_s);
        m_wa.emit_i32_const(m_string_to_iov_loc_map[x.m_s]);
    }

    void process_ArrayConstant_value(void* data, ASR::ttype_t* type, size_t i) {
        type = ASRUtils::type_get_past_array(type);
        int kind = ASRUtils::extract_kind_from_ttype_t(type);

        switch (type->type) {
            case ASR::ttypeType::Integer: {
                switch (kind) {
                    case 1: {
                        int8_t val = ((int8_t*)data)[i];
                        m_wa.emit_i32_const(val); break;
                    }
                    case 2: {
                        int16_t val = ((int16_t*)data)[i];
                        m_wa.emit_i32_const(val); break;
                    }
                    case 4: {
                        int32_t val = ((int32_t*)data)[i];
                        m_wa.emit_i32_const(val); break;
                    }
                    case 8: {
                        int64_t val = ((int64_t*)data)[i];
                        // Preserves the existing low-32-bit emission.
                        m_wa.emit_i32_const(static_cast<int32_t>(val)); break;
                    }
                    default:
                        throw CodeGenError("process_ArrayConstant_value: Integer kind not supported");
                }
                break;
            }
            case ASR::ttypeType::Real: {
                switch (kind) {
                    case 4: {
                        float val = ((float*)data)[i];
                        m_wa.emit_f32_const(val); break;
                    }
                    case 8: {
                        double val = ((double*)data)[i];
                        // Preserves the existing single-precision emission.
                        m_wa.emit_f32_const(static_cast<float>(val)); break;
                    }
                    default:
                        throw CodeGenError("process_ArrayConstant_value: Real kind not supported");
                }
                break;
            }
            case ASR::ttypeType::Logical: {
                if (kind == 4) {
                    int32_t val = ((int32_t*)data)[i];
                    m_wa.emit_i32_const(val);
                } else {
                    throw CodeGenError("process_ArrayConstant_value: Logical kind not supported");
                }
                break;
            }
            case ASR::ttypeType::String: {
                ASR::String_t* char_type = ASR::down_cast<ASR::String_t>(type);
                int len = ASRUtils::extract_value(char_type->m_len, len)? len : 0;
                char* data_char = (char*)data + i*len;
                // take first len characters
                char* new_char = new char[len];
                for (int j = 0; j < len; j++) {
                    new_char[j] = data_char[j];
                }
                std::string str = '\"' + std::string(new_char) + '\"';
                emit_string(str);
                m_wa.emit_i32_const(m_string_to_iov_loc_map[str]);
                break;
            }
            default: {
                throw CodeGenError("process_ArrayConstant_value: Type not supported");
            }
        }
    }

    void visit_ArrayConstant(const ASR::ArrayConstant_t &x) {
        // Todo: Add a check here if there is memory available to store the
        // given string
        uint32_t cur_mem_loc = avail_mem_loc;
        for (size_t i = 0; i < (size_t) ASRUtils::get_fixed_size_of_array(x.m_type); i++) {
            // emit memory location to store array element
            m_wa.emit_i32_const(avail_mem_loc);

            process_ArrayConstant_value(x.m_data, x.m_type, i);
            int element_size_in_bytes = emit_memory_store(x.m_type, const_cast<ASR::expr_t*>(&x.base));
            avail_mem_loc += element_size_in_bytes;
        }
        // leave array location in memory on the stack
        m_wa.emit_i32_const(cur_mem_loc);
    }

    void visit_IntrinsicElementalFunction(
            const ASR::IntrinsicElementalFunction_t &x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        switch (x.m_intrinsic_id) {
            case static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::Abs): {
                LCOMPILERS_ASSERT(x.n_args == 1);
                ASR::ttype_t *arg_type = ASRUtils::expr_type(x.m_args[0]);
                int kind = ASRUtils::extract_kind_from_ttype_t(arg_type);
                this->visit_expr(*x.m_args[0]);
                if (ASRUtils::is_real(*arg_type)) {
                    if (kind == 4) {
                        m_wa.emit_f32_abs();
                    } else if (kind == 8) {
                        m_wa.emit_f64_abs();
                    } else {
                        throw CodeGenError("Abs: Unsupported real kind");
                    }
                } else if (ASRUtils::is_integer(*arg_type)) {
                    // abs(x) = x >= 0 ? x : -x (branchless with select)
                    // Stack order for select: [val1, val2, cond]
                    // Returns val1 if cond != 0, else val2
                    if (kind == 4) {
                        m_wa.emit_global_set(m_compiler_globals[tmp_reg_i32]);
                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]);  // x (val1)
                        m_wa.emit_i32_const(0);
                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]);
                        m_wa.emit_i32_sub();  // -x (val2)
                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]);
                        m_wa.emit_i32_const(0);
                        m_wa.emit_i32_ge_s();  // x >= 0 (condition)
                        m_wa.emit_select();
                    } else if (kind == 8) {
                        m_wa.emit_global_set(m_compiler_globals[tmp_reg_i64]);
                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_i64]);  // x (val1)
                        m_wa.emit_i64_const(0);
                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_i64]);
                        m_wa.emit_i64_sub();  // -x (val2)
                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_i64]);
                        m_wa.emit_i64_const(0);
                        m_wa.emit_i64_ge_s();  // x >= 0 (condition)
                        m_wa.emit_select();
                    } else {
                        throw CodeGenError("Abs: Unsupported integer kind");
                    }
                } else {
                    throw CodeGenError("Abs: Unsupported type");
                }
                break;
            }
            case static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::Isnan): {
                LCOMPILERS_ASSERT(x.n_args == 1);
                ASR::ttype_t *arg_type = ASRUtils::expr_type(x.m_args[0]);
                int kind = ASRUtils::extract_kind_from_ttype_t(arg_type);
                this->visit_expr(*x.m_args[0]);
                if (kind == 4) {
                    m_wa.emit_global_set(m_compiler_globals[tmp_reg_f32]);
                    m_wa.emit_global_get(m_compiler_globals[tmp_reg_f32]);
                    m_wa.emit_global_get(m_compiler_globals[tmp_reg_f32]);
                    m_wa.emit_f32_ne();
                } else if (kind == 8) {
                    m_wa.emit_global_set(m_compiler_globals[tmp_reg_f64]);
                    m_wa.emit_global_get(m_compiler_globals[tmp_reg_f64]);
                    m_wa.emit_global_get(m_compiler_globals[tmp_reg_f64]);
                    m_wa.emit_f64_ne();
                } else {
                    throw CodeGenError("Isnan: Unsupported real kind");
                }
                break;
            }
            case static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::Max): {
                LCOMPILERS_ASSERT(x.n_args >= 2);
                ASR::ttype_t *arg_type = ASRUtils::expr_type(x.m_args[0]);
                int kind = ASRUtils::extract_kind_from_ttype_t(arg_type);
                this->visit_expr(*x.m_args[0]);
                for (size_t i = 1; i < x.n_args; i++) {
                    this->visit_expr(*x.m_args[i]);
                    if (ASRUtils::is_real(*arg_type)) {
                        if (kind == 4) {
                            m_wa.emit_f32_max();
                        } else if (kind == 8) {
                            m_wa.emit_f64_max();
                        } else {
                            throw CodeGenError("Max: Unsupported real kind");
                        }
                    } else if (ASRUtils::is_integer(*arg_type)) {
                        // max(a, b) = a > b ? a : b
                        // Stack: [a, b] -> need [val1=a, val2=b, cond=a>b]
                        // Returns val1=a if a > b, else val2=b
                        if (kind == 4) {
                            m_wa.emit_global_set(m_compiler_globals[tmp_reg_i32]);  // b
                            m_wa.emit_global_set(m_compiler_globals[tmp_reg2_i32]); // a
                            m_wa.emit_global_get(m_compiler_globals[tmp_reg2_i32]); // a (val1)
                            m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]);  // b (val2)
                            m_wa.emit_global_get(m_compiler_globals[tmp_reg2_i32]);
                            m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]);
                            m_wa.emit_i32_gt_s();  // a > b (condition)
                            m_wa.emit_select();
                        } else if (kind == 8) {
                            m_wa.emit_global_set(m_compiler_globals[tmp_reg_i64]);  // b
                            m_wa.emit_global_set(m_compiler_globals[tmp_reg2_i64]); // a
                            m_wa.emit_global_get(m_compiler_globals[tmp_reg2_i64]); // a (val1)
                            m_wa.emit_global_get(m_compiler_globals[tmp_reg_i64]);  // b (val2)
                            m_wa.emit_global_get(m_compiler_globals[tmp_reg2_i64]);
                            m_wa.emit_global_get(m_compiler_globals[tmp_reg_i64]);
                            m_wa.emit_i64_gt_s();  // a > b (condition)
                            m_wa.emit_select();
                        } else {
                            throw CodeGenError("Max: Unsupported integer kind");
                        }
                    } else {
                        throw CodeGenError("Max: Unsupported type");
                    }
                }
                break;
            }
            case static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::Min): {
                LCOMPILERS_ASSERT(x.n_args >= 2);
                ASR::ttype_t *arg_type = ASRUtils::expr_type(x.m_args[0]);
                int kind = ASRUtils::extract_kind_from_ttype_t(arg_type);
                this->visit_expr(*x.m_args[0]);
                for (size_t i = 1; i < x.n_args; i++) {
                    this->visit_expr(*x.m_args[i]);
                    if (ASRUtils::is_real(*arg_type)) {
                        if (kind == 4) {
                            m_wa.emit_f32_min();
                        } else if (kind == 8) {
                            m_wa.emit_f64_min();
                        } else {
                            throw CodeGenError("Min: Unsupported real kind");
                        }
                    } else if (ASRUtils::is_integer(*arg_type)) {
                        // min(a, b) = a < b ? a : b
                        // Stack: [a, b] -> need [val1=a, val2=b, cond=a<b]
                        // Returns val1=a if a < b, else val2=b
                        if (kind == 4) {
                            m_wa.emit_global_set(m_compiler_globals[tmp_reg_i32]);  // b
                            m_wa.emit_global_set(m_compiler_globals[tmp_reg2_i32]); // a
                            m_wa.emit_global_get(m_compiler_globals[tmp_reg2_i32]); // a (val1)
                            m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]);  // b (val2)
                            m_wa.emit_global_get(m_compiler_globals[tmp_reg2_i32]);
                            m_wa.emit_global_get(m_compiler_globals[tmp_reg_i32]);
                            m_wa.emit_i32_lt_s();  // a < b (condition)
                            m_wa.emit_select();
                        } else if (kind == 8) {
                            m_wa.emit_global_set(m_compiler_globals[tmp_reg_i64]);  // b
                            m_wa.emit_global_set(m_compiler_globals[tmp_reg2_i64]); // a
                            m_wa.emit_global_get(m_compiler_globals[tmp_reg2_i64]); // a (val1)
                            m_wa.emit_global_get(m_compiler_globals[tmp_reg_i64]);  // b (val2)
                            m_wa.emit_global_get(m_compiler_globals[tmp_reg2_i64]);
                            m_wa.emit_global_get(m_compiler_globals[tmp_reg_i64]);
                            m_wa.emit_i64_lt_s();  // a < b (condition)
                            m_wa.emit_select();
                        } else {
                            throw CodeGenError("Min: Unsupported integer kind");
                        }
                    } else {
                        throw CodeGenError("Min: Unsupported type");
                    }
                }
                break;
            }
            default: {
                throw CodeGenError("IntrinsicElementalFunction: " +
                    ASRUtils::IntrinsicElementalFunctionRegistry::
                        get_intrinsic_function_name(x.m_intrinsic_id) +
                    " not implemented for WASM backend");
            }
        }
    }

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        if (x.m_value) {
            this->visit_expr(*x.m_value);
            return;
        }

        ASR::Function_t *fn = get_called_function(x.m_name, x.base.base.loc);

        for (size_t i = 0; i < x.n_args; i++) {
            visit_expr(*x.m_args[i].m_value);
        }

        uint64_t hash = get_hash((ASR::asr_t *)fn);
        if (m_func_name_idx_map.find(hash) != m_func_name_idx_map.end()) {
            m_wa.emit_call(m_func_name_idx_map[hash].index);
        } else {
            if (strcmp(fn->m_name, "_lfortran_caimag") == 0) {
                LCOMPILERS_ASSERT(x.n_args == 1);
                m_wa.emit_global_set(m_compiler_globals[tmp_reg_f32]);
                m_wa.emit_drop();
                m_wa.emit_global_get(m_compiler_globals[tmp_reg_f32]);
            } else if (strcmp(fn->m_name, "_lfortran_sfmod") == 0) {
                INCLUDE_RUNTIME_FUNC(fmod_f32);
                m_wa.emit_call(m_rt_func_used_idx[fmod_f32]);
            } else if (strcmp(fn->m_name, "_lfortran_dfmod") == 0) {
                INCLUDE_RUNTIME_FUNC(fmod_f64);
                m_wa.emit_call(m_rt_func_used_idx[fmod_f64]);
            } else if (strcmp(fn->m_name, "_lfortran_zaimag") == 0) {
                m_wa.emit_global_set(m_compiler_globals[tmp_reg_f64]);
                m_wa.emit_drop();
                m_wa.emit_global_get(m_compiler_globals[tmp_reg_f64]);
            } else {
                throw CodeGenError("FunctionCall: Function " + std::string(fn->m_name) + " not found");
            }
        }
    }

    void temp_value_set(ASR::expr_t* expr) {
        auto ttype = ASRUtils::type_get_past_array(ASRUtils::expr_type(expr));
        auto kind = ASRUtils::extract_kind_from_ttype_t(ttype);
        GLOBAL_VAR global_var;
        switch (ttype->type) {
            case ASR::ttypeType::Integer: {
                switch (kind) {
                    case 4: global_var = tmp_reg_i32; break;
                    case 8: global_var = tmp_reg_i64; break;
                    default: throw CodeGenError(
                        "temp_value_set: Unsupported Integer kind");
                }
                break;
            }
            case ASR::ttypeType::Real: {
                switch (kind) {
                    case 4: global_var = tmp_reg_f32; break;
                    case 8: global_var = tmp_reg_f64; break;
                    default: throw CodeGenError(
                        "temp_value_set: Unsupported Real kind");
                }
                break;
            }
            case ASR::ttypeType::Logical: {
                switch (kind) {
                    case 4: global_var = tmp_reg_i32; break;
                    default: throw CodeGenError(
                        "temp_value_set: Unsupported Logical kind");
                }
                break;
            }
            case ASR::ttypeType::String: {
                switch (kind) {
                    case 4: global_var = tmp_reg_i32; break;
                    case 8: global_var = tmp_reg_i64; break;
                    default: throw CodeGenError(
                        "temp_value_set: Unsupported String kind");
                }
                break;
            }
            default: {
                throw CodeGenError("temp_value_set: Type " +
                                   ASRUtils::type_to_str_fortran_expr(ttype, expr) +
                                   " not yet supported");
            }
        }
        m_wa.emit_global_set(m_compiler_globals[global_var]);
    }

    void temp_value_get(ASR::expr_t* expr) {
        auto ttype = ASRUtils::type_get_past_array(ASRUtils::expr_type(expr));
        auto kind = ASRUtils::extract_kind_from_ttype_t(ttype);
        GLOBAL_VAR global_var;
        switch (ttype->type) {
            case ASR::ttypeType::Integer: {
                switch (kind) {
                    case 4: global_var = tmp_reg_i32; break;
                    case 8: global_var = tmp_reg_i64; break;
                    default: throw CodeGenError(
                        "temp_value_get: Unsupported Integer kind");
                }
                break;
            }
            case ASR::ttypeType::Real: {
                switch (kind) {
                    case 4: global_var = tmp_reg_f32; break;
                    case 8: global_var = tmp_reg_f64; break;
                    default: throw CodeGenError(
                        "temp_value_get: Unsupported Real kind");
                }
                break;
            }
            case ASR::ttypeType::Logical: {
                switch (kind) {
                    case 4: global_var = tmp_reg_i32; break;
                    default: throw CodeGenError(
                        "temp_value_get: Unsupported Logical kind");
                }
                break;
            }
            case ASR::ttypeType::String: {
                switch (kind) {
                    case 4: global_var = tmp_reg_i32; break;
                    case 8: global_var = tmp_reg_i64; break;
                    default: throw CodeGenError(
                        "temp_value_get: Unsupported String kind");
                }
                break;
            }
            default: {
                throw CodeGenError("temp_value_get: Type " +
                                   ASRUtils::type_to_str_fortran_expr(ttype, expr) +
                                   " not yet supported");
            }
        }
        m_wa.emit_global_get(m_compiler_globals[global_var]);
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        ASR::Function_t *s = get_called_function(x.m_name, x.base.base.loc);

        Vec<ASR::expr_t *> vars_passed_by_refs;
        vars_passed_by_refs.reserve(m_al, s->n_args);
        if (x.n_args == s->n_args) {
            for (size_t i = 0; i < x.n_args; i++) {
                ASR::Variable_t *arg = ASRUtils::EXPR2VAR(s->m_args[i]);
                if (arg->m_intent == ASRUtils::intent_out ||
                    arg->m_intent == ASRUtils::intent_inout ||
                    arg->m_intent == ASRUtils::intent_unspecified) {
                    vars_passed_by_refs.push_back(m_al, x.m_args[i].m_value);
                }
                visit_expr(*x.m_args[i].m_value);
            }
        } else {
            throw CodeGenError(
                "visitSubroutineCall: Number of arguments passed do not match "
                "the number of parameters");
        }

        uint64_t hash = get_hash((ASR::asr_t *)s);
        if (m_func_name_idx_map.find(hash) != m_func_name_idx_map.end()) {
            m_wa.emit_call(m_func_name_idx_map[hash].index);
        } else {
            throw CodeGenError("SubroutineCall: Function " + std::string(s->m_name) + " not found");
        }
        for (int i = (int)vars_passed_by_refs.size() - 1; i >= 0; i--) {
            ASR::expr_t* return_expr = vars_passed_by_refs[i];
            if( ASR::is_a<ASR::ArrayPhysicalCast_t>(*return_expr) ) {
                return_expr = ASR::down_cast<ASR::ArrayPhysicalCast_t>(return_expr)->m_arg;
            }
            if (ASR::is_a<ASR::Var_t>(*return_expr)) {
                ASR::Variable_t* return_var = ASRUtils::EXPR2VAR(return_expr);
                emit_var_set(return_var);
            } else if (ASR::is_a<ASR::ArrayItem_t>(*return_expr)) {
                temp_value_set(return_expr);
                emit_array_item_address_onto_stack(*(ASR::down_cast<ASR::ArrayItem_t>(return_expr)));
                temp_value_get(return_expr);
                emit_memory_store(return_expr);
            } else {
                LCOMPILERS_ASSERT(false);
            }
        }
    }

    inline ASR::ttype_t *extract_ttype_t_from_expr(ASR::expr_t *expr) {
        return ASRUtils::expr_type(expr);
    }

    void extract_kinds(const ASR::Cast_t &x, int &arg_kind, int &dest_kind) {
        dest_kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        ASR::ttype_t *curr_type = extract_ttype_t_from_expr(x.m_arg);
        LCOMPILERS_ASSERT(curr_type != nullptr)
        arg_kind = ASRUtils::extract_kind_from_ttype_t(curr_type);
    }

    void visit_ArrayPhysicalCast(const ASR::ArrayPhysicalCast_t& x) {
        this->visit_expr(*x.m_arg);
    }

    void visit_Cast(const ASR::Cast_t &x) {
        if (x.m_value) {
            this->visit_expr(*x.m_value);
            return;
        }
        this->visit_expr(*x.m_arg);
        switch (x.m_kind) {
            case (ASR::cast_kindType::IntegerToReal): {
                int arg_kind = -1, dest_kind = -1;
                extract_kinds(x, arg_kind, dest_kind);
                if (arg_kind > 0 && dest_kind > 0) {
                    if (arg_kind == 4 && dest_kind == 4) {
                        m_wa.emit_f32_convert_i32_s();
                    } else if (arg_kind == 8 && dest_kind == 8) {
                        m_wa.emit_f64_convert_i64_s();
                    } else if (arg_kind == 4 && dest_kind == 8) {
                        m_wa.emit_f64_convert_i32_s();
                    } else if (arg_kind == 8 && dest_kind == 4) {
                        m_wa.emit_f32_convert_i64_s();
                    } else {
                        std::string msg = "Conversion from " +
                                          std::to_string(arg_kind) + " to " +
                                          std::to_string(dest_kind) +
                                          " not implemented yet.";
                        throw CodeGenError(msg);
                    }
                }
                break;
            }
            case (ASR::cast_kindType::RealToInteger): {
                int arg_kind = -1, dest_kind = -1;
                extract_kinds(x, arg_kind, dest_kind);
                if (arg_kind > 0 && dest_kind > 0) {
                    if (arg_kind == 4 && dest_kind == 4) {
                        m_wa.emit_i32_trunc_f32_s();
                    } else if (arg_kind == 8 && dest_kind == 8) {
                        m_wa.emit_i64_trunc_f64_s();
                    } else if (arg_kind == 4 && dest_kind == 8) {
                        m_wa.emit_i64_trunc_f32_s();
                    } else if (arg_kind == 8 && dest_kind == 4) {
                        m_wa.emit_i32_trunc_f64_s();
                    } else {
                        std::string msg = "Conversion from " +
                                          std::to_string(arg_kind) + " to " +
                                          std::to_string(dest_kind) +
                                          " not implemented yet.";
                        throw CodeGenError(msg);
                    }
                }
                break;
            }
            case (ASR::cast_kindType::RealToComplex): {
                int arg_kind = -1, dest_kind = -1;
                extract_kinds(x, arg_kind, dest_kind);
                if (arg_kind == dest_kind) {

                } else if (arg_kind == 4 && dest_kind == 8) {
                    m_wa.emit_f64_promote_f32();
                } else if (arg_kind == 8 && dest_kind == 4) {
                    m_wa.emit_f32_demote_f64();
                } else {
                    std::string msg = "RealToComplex: Conversion from " +
                                        std::to_string(arg_kind) + " to " +
                                        std::to_string(dest_kind) +
                                        " not implemented yet.";
                    throw CodeGenError(msg);
                }
                switch(dest_kind)
                {
                    case 4:
                        m_wa.emit_f32_const(0.0);
                        break;
                    case 8:
                        m_wa.emit_f64_const(0.0);
                        break;
                    default:
                        throw CodeGenError("RealToComplex: Only 32 and 64 bits real kinds are supported.");
                }
                break;
            }
            case (ASR::cast_kindType::IntegerToComplex): {
                int arg_kind = -1, dest_kind = -1;
                extract_kinds(x, arg_kind, dest_kind);
                if (arg_kind > 0 && dest_kind > 0) {
                    if (arg_kind == 4 && dest_kind == 4) {
                        m_wa.emit_f32_convert_i32_s();
                    } else if (arg_kind == 8 && dest_kind == 8) {
                        m_wa.emit_f64_convert_i64_s();
                    } else if (arg_kind == 4 && dest_kind == 8) {
                        m_wa.emit_f64_convert_i32_s();
                    } else if (arg_kind == 8 && dest_kind == 4) {
                        m_wa.emit_f32_convert_i64_s();
                    } else {
                        std::string msg = "IntegerToComplex: Conversion from " +
                                          std::to_string(arg_kind) + " to " +
                                          std::to_string(dest_kind) +
                                          " not implemented yet.";
                        throw CodeGenError(msg);
                    }
                }
                switch(dest_kind)
                {
                    case 4:
                        m_wa.emit_f32_const(0.0);
                        break;
                    case 8:
                        m_wa.emit_f64_const(0.0);
                        break;
                    default:
                        throw CodeGenError("RealToComplex: Only 32 and 64 bits real kinds are supported.");
                }
                break;
            }
            case (ASR::cast_kindType::IntegerToLogical): {
                int arg_kind = -1, dest_kind = -1;
                extract_kinds(x, arg_kind, dest_kind);
                if (arg_kind > 0 && dest_kind > 0) {
                    if (arg_kind == 4 && dest_kind == 4) {
                        m_wa.emit_i32_eqz();
                        m_wa.emit_i32_eqz();
                    } else if (arg_kind == 8 && dest_kind == 4) {
                        m_wa.emit_i64_eqz();
                        m_wa.emit_i64_eqz();
                        m_wa.emit_i32_wrap_i64();
                    } else {
                        std::string msg = "Conversion from kinds " +
                                          std::to_string(arg_kind) + " to " +
                                          std::to_string(dest_kind) +
                                          " not supported";
                        throw CodeGenError(msg);
                    }
                }
                break;
            }
            case (ASR::cast_kindType::RealToLogical): {
                int arg_kind = -1, dest_kind = -1;
                extract_kinds(x, arg_kind, dest_kind);
                if (arg_kind > 0 && dest_kind > 0) {
                    if (arg_kind == 4 && dest_kind == 4) {
                        m_wa.emit_f32_const(0.0);
                        m_wa.emit_f32_eq();
                        m_wa.emit_i32_eqz();
                    } else if (arg_kind == 8 && dest_kind == 4) {
                        m_wa.emit_f64_const(0.0);
                        m_wa.emit_f64_eq();
                        m_wa.emit_i64_eqz();
                        m_wa.emit_i32_wrap_i64();
                    } else {
                        std::string msg = "Conversion from kinds " +
                                          std::to_string(arg_kind) + " to " +
                                          std::to_string(dest_kind) +
                                          " not supported";
                        throw CodeGenError(msg);
                    }
                }
                break;
            }
            case (ASR::cast_kindType::StringToLogical): {
                throw CodeGenError(R"""(STrings are not supported yet)""",
                                   x.base.base.loc);
                break;
            }
            case (ASR::cast_kindType::ComplexToLogical): {
                int arg_kind = -1, dest_kind = -1;
                extract_kinds(x, arg_kind, dest_kind);
                if (arg_kind == 4) {
                    INCLUDE_RUNTIME_FUNC(abs_c32);
                    m_wa.emit_call(m_rt_func_used_idx[abs_c32]);
                    m_wa.emit_f32_const(0.0);
                    m_wa.emit_f32_gt();
                } else if (arg_kind == 8) {
                    INCLUDE_RUNTIME_FUNC(abs_c64);
                    m_wa.emit_call(m_rt_func_used_idx[abs_c64]);
                    m_wa.emit_f64_const(0.0);
                    m_wa.emit_f64_gt();
                } else {
                    std::string msg = "ComplexToLogical: Conversion from kinds " +
                                        std::to_string(arg_kind) + " to " +
                                        std::to_string(dest_kind) +
                                        " not supported";
                    throw CodeGenError(msg);
                }
                break;
            }
            case (ASR::cast_kindType::LogicalToInteger): {
                int arg_kind = -1, dest_kind = -1;
                extract_kinds(x, arg_kind, dest_kind);
                if (arg_kind > 0 && dest_kind > 0) {
                    if (arg_kind == 4 && dest_kind == 8) {
                        m_wa.emit_i64_extend_i32_s();
                    } else if (arg_kind == 4 && dest_kind == 4) {
                    } else {
                        std::string msg = "Conversion from kinds " +
                                          std::to_string(arg_kind) + " to " +
                                          std::to_string(dest_kind) +
                                          " not supported";
                        throw CodeGenError(msg);
                    }
                }
                break;
            }
            case (ASR::cast_kindType::LogicalToLogical): {
                // No conversion needed for logical-to-logical in WASM
                break;
            }
            case (ASR::cast_kindType::LogicalToReal): {
                int arg_kind = -1, dest_kind = -1;
                extract_kinds(x, arg_kind, dest_kind);
                if (arg_kind > 0 && dest_kind > 0) {
                    if (arg_kind == 4 && dest_kind == 4) {
                        m_wa.emit_f32_convert_i32_s();
                    } else if (arg_kind == 4 && dest_kind == 8) {
                        m_wa.emit_f64_convert_i32_s();
                    } else {
                        std::string msg = "Conversion from kinds " +
                                          std::to_string(arg_kind) + " to " +
                                          std::to_string(dest_kind) +
                                          " not supported";
                        throw CodeGenError(msg);
                    }
                }
                break;
            }
            case (ASR::cast_kindType::IntegerToInteger): {
                int arg_kind = -1, dest_kind = -1;
                extract_kinds(x, arg_kind, dest_kind);
                if (arg_kind > 0 && dest_kind > 0 && arg_kind != dest_kind) {
                    if (arg_kind == 4 && dest_kind == 8) {
                        m_wa.emit_i64_extend_i32_s();
                    } else if (arg_kind == 8 && dest_kind == 4) {
                        m_wa.emit_i32_wrap_i64();
                    } else {
                        std::string msg = "Conversion from " +
                                          std::to_string(arg_kind) + " to " +
                                          std::to_string(dest_kind) +
                                          " not implemented yet.";
                        throw CodeGenError(msg);
                    }
                }
                break;
            }
            case (ASR::cast_kindType::RealToReal): {
                int arg_kind = -1, dest_kind = -1;
                extract_kinds(x, arg_kind, dest_kind);
                if (arg_kind > 0 && dest_kind > 0 && arg_kind != dest_kind) {
                    if (arg_kind == 4 && dest_kind == 8) {
                        m_wa.emit_f64_promote_f32();
                    } else if (arg_kind == 8 && dest_kind == 4) {
                        m_wa.emit_f32_demote_f64();
                    } else {
                        std::string msg = "Conversion from " +
                                          std::to_string(arg_kind) + " to " +
                                          std::to_string(dest_kind) +
                                          " not implemented yet.";
                        throw CodeGenError(msg);
                    }
                }
                break;
            }
            case (ASR::cast_kindType::ComplexToComplex): {
                int arg_kind = -1, dest_kind = -1;
                extract_kinds(x, arg_kind, dest_kind);
                if (arg_kind > 0 && dest_kind > 0 && arg_kind != dest_kind) {
                    if (arg_kind == 4 && dest_kind == 8) {
                        m_wa.emit_f64_promote_f32();
                        m_wa.emit_global_set(m_compiler_globals[tmp_reg_f64]);
                        m_wa.emit_f64_promote_f32();
                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_f64]);
                    } else if (arg_kind == 8 && dest_kind == 4) {
                        m_wa.emit_f32_demote_f64();
                        m_wa.emit_global_set(m_compiler_globals[tmp_reg_f32]);
                        m_wa.emit_f32_demote_f64();
                        m_wa.emit_global_get(m_compiler_globals[tmp_reg_f32]);
                    } else {
                        std::string msg = "ComplexToComplex: Conversion from " +
                                          std::to_string(arg_kind) + " to " +
                                          std::to_string(dest_kind) +
                                          " not implemented yet.";
                        throw CodeGenError(msg);
                    }
                }
                break;
            }
            case (ASR::cast_kindType::ComplexToReal): {
                m_wa.emit_drop(); // drop imag part
                int arg_kind = -1, dest_kind = -1;
                extract_kinds(x, arg_kind, dest_kind);
                if (arg_kind > 0 && dest_kind > 0 && arg_kind != dest_kind) {
                    if (arg_kind == 4 && dest_kind == 8) {
                        m_wa.emit_f64_promote_f32();
                    } else if (arg_kind == 8 && dest_kind == 4) {
                        m_wa.emit_f32_demote_f64();
                    } else {
                        std::string msg = "ComplexToReal: Conversion from " +
                                          std::to_string(arg_kind) + " to " +
                                          std::to_string(dest_kind) +
                                          " not implemented yet.";
                        throw CodeGenError(msg);
                    }
                }
                break;
            }
            default:
                throw CodeGenError("Cast kind not implemented");
        }
    }

    void visit_ComplexRe(const ASR::ComplexRe_t &x) {
        this->visit_expr(*x.m_arg);
        m_wa.emit_drop();
    }

    void visit_ComplexIm(const ASR::ComplexIm_t &x) {
        this->visit_expr(*x.m_arg);

        int a_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(x.m_arg));
        m_wa.emit_global_set((a_kind == 4) ? m_compiler_globals[tmp_reg_f32]
            : m_compiler_globals[tmp_reg_f64]);
        m_wa.emit_drop();
        m_wa.emit_global_get((a_kind == 4) ? m_compiler_globals[tmp_reg_f32]
            : m_compiler_globals[tmp_reg_f64]);
    }

    void emit_call_fd_write(int filetype, const std::string &str, int iov_vec_len, int return_val_mem_loc) {
        m_wa.emit_i32_const(filetype); // file type: 1 for stdout
        m_wa.emit_i32_const(m_string_to_iov_loc_map[str]); // iov location
        m_wa.emit_i32_const(iov_vec_len); // size of iov vector
        m_wa.emit_i32_const(return_val_mem_loc); // mem_loction to return no. of bytes written
        // call WASI fd_write
        m_wa.emit_call(m_import_func_idx_map[fd_write]);
        m_wa.emit_drop();
    }

    void visit_StringFormat(const ASR::StringFormat_t &x) {
        if (x.n_dtio_bindings > 0) {
            throw CodeGenError("user-defined derived-type output is not "
                "supported by the WASM backend yet", x.base.base.loc);
        }
        if(x.m_fmt){
           //TODO :: respect fmt.
        }
        if (x.m_kind == ASR::string_format_kindType::FormatFortranLeadingBlank
                && x.n_args > 0) {
            emit_call_fd_write(1, " ", 1, 0);
        }
        for (size_t i = 0; i < x.n_args; i++) {
            ASR::expr_t *v = x.m_args[i];
            ASR::ttype_t *t = ASRUtils::expr_type(v);
            int a_kind = ASRUtils::extract_kind_from_ttype_t(t);
            if(i > 0){
                emit_call_fd_write(1, " ", 1, 0);
            }
            // TODO : Support array printing in backend.
            if (ASRUtils::is_integer(*t) || ASRUtils::is_logical(*t)) {
                INCLUDE_RUNTIME_FUNC(print_i64);
                this->visit_expr(*v);
                switch (a_kind) {
                    case 4: {
                        m_wa.emit_i64_extend_i32_s();
                        m_wa.emit_call(m_rt_func_used_idx[print_i64]);
                        break;
                    }
                    case 8: {
                        m_wa.emit_call(m_rt_func_used_idx[print_i64]);
                        break;
                    }
                    default: {
                        throw CodeGenError(
                            R"""(Printing support is currently available only
                                            for 32, and 64 bit integer kinds.)""");
                    }
                }
            } else if (ASRUtils::is_real(*t)) {
                INCLUDE_RUNTIME_FUNC(print_i64);
                INCLUDE_RUNTIME_FUNC(print_f64);
                this->visit_expr(*v);
                switch (a_kind) {
                    case 4: {
                        m_wa.emit_f64_promote_f32();
                        m_wa.emit_call(m_rt_func_used_idx[print_f64]);
                        break;
                    }
                    case 8: {
                        m_wa.emit_call(m_rt_func_used_idx[print_f64]);
                        break;
                    }
                    default: {
                        throw CodeGenError(
                            R"""(Printing support is available only
                                            for 32, and 64 bit real kinds.)""");
                    }
                }
            } else if (ASRUtils::is_character(*t)) {
                m_wa.emit_i32_const(1); // file type: 1 for stdout
                this->visit_expr(*v);
                m_wa.emit_i32_const(1); // size of iov vector
                m_wa.emit_i32_const(0); // mem_loction to return no. of bytes written

                // call WASI fd_write
                m_wa.emit_call(m_import_func_idx_map[fd_write]);
                m_wa.emit_drop();
            } else if (ASRUtils::is_complex(*t)) {
                INCLUDE_RUNTIME_FUNC(print_i64);
                INCLUDE_RUNTIME_FUNC(print_f64);
                emit_call_fd_write(1, "(", 1, 0);
                this->visit_expr(*v);
                if (a_kind == 4) {
                    m_wa.emit_f64_promote_f32();
                    m_wa.emit_global_set(m_compiler_globals[tmp_reg_f64]);
                    m_wa.emit_f64_promote_f32();
                } else {
                    m_wa.emit_global_set(m_compiler_globals[tmp_reg_f64]);
                }
                m_wa.emit_call(m_rt_func_used_idx[print_f64]);
                emit_call_fd_write(1, ",", 1, 0);
                m_wa.emit_global_get(m_compiler_globals[tmp_reg_f64]);
                m_wa.emit_call(m_rt_func_used_idx[print_f64]);
                emit_call_fd_write(1, ")", 1, 0);
            }
        }
        emit_call_fd_write(1, "\n", 1, 0);
    }

    void visit_Print(const ASR::Print_t &x) {
        if( ASR::is_a<ASR::StringFormat_t>(*x.m_text)){ // loop on stringformat args only.
            this->visit_expr(*x.m_text);
        } else if (ASRUtils::is_character(*ASRUtils::expr_type(x.m_text)) &&
                !ASRUtils::is_array(ASRUtils::expr_type(x.m_text))) { //handle the string and return.
            m_wa.emit_i32_const(1); // file type: 1 for stdout
            this->visit_expr(*x.m_text);// iov location
            m_wa.emit_i32_const(1); // size of iov vector
            m_wa.emit_i32_const(0); // mem_loction to return no. of bytes written
            // call WASI fd_write
            m_wa.emit_call(m_import_func_idx_map[fd_write]);
            m_wa.emit_drop();
            emit_call_fd_write(1, "\n", 1, 0);
            return;
        }
    }

    void visit_FileWrite(const ASR::FileWrite_t &x) {
        if (x.m_unit != nullptr) {
            if (ASR::is_a<ASR::IntegerConstant_t>(*x.m_unit)) {
                    int64_t unit = ASR::down_cast<ASR::IntegerConstant_t>(x.m_unit)->m_n;
                    if (unit != 6) { //6 is default unit
                        diag.codegen_error_label(
                            "Only unit=6 (stdout) is supported in WASM write()",
                            {x.m_unit->base.loc}, "not implemented");
                        throw CodeGenAbort();
                    }
                } else {
                    diag.codegen_error_label(
                        "Non-constant unit in write() is not supported in WASM",
                        {x.m_unit->base.loc}, "not implemented");
                    throw CodeGenAbort();
                }
        }
        if( x.n_values == 1 && ASR::is_a<ASR::StringFormat_t>(*x.m_values[0])){ // loop on stringformat args only.
            this->visit_expr(*x.m_values[0]);
        } else if (x.n_values == 1 &&
                ASRUtils::is_character(*ASRUtils::expr_type(x.m_values[0])) &&
                !ASRUtils::is_array(ASRUtils::expr_type(x.m_values[0]))) { //handle the string and return.
            m_wa.emit_i32_const(1); // file type: 1 for stdout
            this->visit_expr(*x.m_values[0]);// iov location
            m_wa.emit_i32_const(1); // size of iov vector
            m_wa.emit_i32_const(0); // mem_loction to return no. of bytes written
            // call WASI fd_write
            m_wa.emit_call(m_import_func_idx_map[fd_write]);
            m_wa.emit_drop();
            emit_call_fd_write(1, "\n", 1, 0);
            return;
        } else {
            throw CodeGenError("FileWrite: Only stringformat or single character argument are supported",
                x.base.base.loc);
        }
    }

    void visit_FileRead(const ASR::FileRead_t &x) {
        if (x.m_fmt != nullptr) {
            diag.codegen_warning_label(
                "format string in read() is not implemented yet and it is "
                "currently treated as '*'",
                {x.m_fmt->base.loc}, "treated as '*'");
        }
        if (x.m_unit != nullptr) {
            diag.codegen_error_label("unit in read() is not implemented yet",
                                     {x.m_unit->base.loc}, "not implemented");
            throw CodeGenAbort();
        }
        diag.codegen_error_label(
            "The intrinsic function read() is not implemented yet in the LLVM "
            "backend",
            {x.base.base.loc}, "not implemented");
        throw CodeGenAbort();
    }

    void print_msg(std::string msg) {
        msg += "\n";
        emit_string(msg);
        emit_call_fd_write(1, msg, 1, 0);
    }

    void wasm_exit() {
        // exit_code would be on stack, so set this exit code using
        // proc_exit(). this exit code would be read by JavaScript glue code
        m_wa.emit_call(m_import_func_idx_map[proc_exit]);
        m_wa.emit_unreachable();  // raise trap/exception
    }

    void visit_ArrayBound(const ASR::ArrayBound_t& x) {
        ASR::dimension_t *m_dims;
        int n_dims = checked_integer_cast<int>(ASRUtils::extract_dimensions_from_ttype(ASRUtils::expr_type(x.m_v), m_dims));
        if (ASRUtils::extract_kind_from_ttype_t(x.m_type) != 4) {
            throw CodeGenError("ArrayBound: Kind 4 only supported currently");
        }

        if (x.m_dim) {
            ASR::expr_t *val = ASRUtils::expr_value(x.m_dim);

            if (!ASR::is_a<ASR::IntegerConstant_t>(*val)) {
                throw CodeGenError("ArrayBound: Only constant dim values supported currently");
            }
            ASR::IntegerConstant_t *dimDir = ASR::down_cast<ASR::IntegerConstant_t>(val);
            if (x.m_bound == ASR::arrayboundType::LBound) {
                this->visit_expr(*m_dims[dimDir->m_n - 1].m_start);
            } else {
                this->visit_expr(*m_dims[dimDir->m_n - 1].m_start);
                this->visit_expr(*m_dims[dimDir->m_n - 1].m_length);
                m_wa.emit_i32_add();
                m_wa.emit_i32_const(1);
                m_wa.emit_i32_sub();
            }
        } else {
            if (x.m_bound == ASR::arrayboundType::LBound) {
                m_wa.emit_i32_const(1);
            } else {
                // emit the whole array size
                if (!m_dims[0].m_length) {
                    throw CodeGenError(
                        "ArrayBound: Dimension length for index 0 does not exist");
                }
                this->visit_expr(*(m_dims[0].m_length));
                for (int i = 1; i < n_dims; i++) {
                    this->visit_expr(*m_dims[i].m_length);
                    m_wa.emit_i32_mul();
                }
            }
        }
    }

    void visit_Stop(const ASR::Stop_t &x) {
        if (x.m_code) {
            print_msg("STOP");
        }
        if (x.m_code &&
            ASRUtils::expr_type(x.m_code)->type == ASR::ttypeType::Integer) {
            this->visit_expr(*x.m_code);
        } else {
            m_wa.emit_i32_const(0);  // zero exit code
        }
        wasm_exit();
    }

    void visit_ErrorStop(const ASR::ErrorStop_t & /* x */) {
        print_msg("ERROR STOP");
        m_wa.emit_i32_const(1);  // non-zero exit code
        wasm_exit();
    }

    void visit_If(const ASR::If_t &x) {
        auto emit_if = [&]() {
            m_wa.emit_if_else([&](){ this->visit_expr(*x.m_test); }, [&](){
                for (size_t i = 0; i < x.n_body; i++) {
                    this->visit_stmt(*x.m_body[i]);
                }
            }, [&](){
                for (size_t i = 0; i < x.n_orelse; i++) {
                    this->visit_stmt(*x.m_orelse[i]);
                }
            });
        };
        if (x.m_name == nullptr) {
            emit_if();
            return;
        }
        // A named IF construct is in a `block`, whose end an EXIT of it
        // goes to.
        m_wa.emit_block([&]() {
            construct_frames.push_back({x.m_name, false, m_wa.nest_lvl, -1});
            emit_if();
            construct_frames.pop_back();
        });
    }

    void visit_WhileLoop(const ASR::WhileLoop_t &x) {
        // emit_loop opens a `loop`, whose start CYCLE goes to, and in it an
        // `if` on the test, whose end EXIT goes to.
        int lvl = m_wa.nest_lvl;
        construct_frames.push_back({x.m_name, true, lvl + 2, lvl + 1});
        m_wa.emit_loop([&](){ this->visit_expr(*x.m_test); }, [&](){
            for (size_t i = 0; i < x.n_body; i++) {
                this->visit_stmt(*x.m_body[i]);
            }
        });
        construct_frames.pop_back();
    }

    // The construct that an EXIT or a CYCLE naming `name` leaves: the
    // innermost loop if it names none.
    const ConstructFrame &construct_frame(const char *name,
            const Location &loc) {
        for (size_t i = construct_frames.size(); i-- > 0;) {
            const ConstructFrame &f = construct_frames[i];
            if (name == nullptr ? f.is_loop
                    : f.name != nullptr && std::string(f.name) == name) {
                return f;
            }
        }
        throw CodeGenError("exit or cycle outside the construct it leaves",
            loc);
    }

    void visit_Exit(const ASR::Exit_t &x) {
        const ConstructFrame &f = construct_frame(x.m_stmt_name,
            x.base.base.loc);
        m_wa.emit_br(m_wa.nest_lvl - f.exit_lvl);
    }

    void visit_Cycle(const ASR::Cycle_t &x) {
        const ConstructFrame &f = construct_frame(x.m_stmt_name,
            x.base.base.loc);
        m_wa.emit_br(m_wa.nest_lvl - f.cycle_lvl);
    }

    // Emits the counted loop `head`, the body of which `body` emits, by the
    // rules of #16398: the start, the end and the step are evaluated once,
    // in that order, before the index is set to the start. A loop that
    // runs no iteration leaves the index at the start. A unit step stops
    // after the iteration with the index at the end; any other step counts
    // down |end - start| / |step|, computed without sign so that a
    // difference that overflows the kind still counts right. Either way the
    // index ends one step past the last iteration. CYCLE goes to the step,
    // EXIT to after the loop-else, which runs when the loop completes.
    void emit_counted_loop(const ASR::do_loop_head_t &head, const char *name,
            const std::function<void()> &body, ASR::stmt_t **orelse,
            size_t n_orelse, const Location &loc) {
        if (head.m_v == nullptr) {
            // Only an EXIT leaves a loop without loop control.
            m_wa.emit_block([&]() {
                int exit_lvl = m_wa.nest_lvl;
                m_wa.emit_plain_loop([&]() {
                    int head_lvl = m_wa.nest_lvl;
                    construct_frames.push_back({name, true, exit_lvl,
                        head_lvl});
                    body();
                    construct_frames.pop_back();
                    m_wa.emit_br(m_wa.nest_lvl - head_lvl);
                });
            });
            return;
        }
        LCOMPILERS_ASSERT(head.m_start != nullptr && head.m_end != nullptr
            && head.m_increment != nullptr);
        bool i64 = loop_index_type(head) == wasm::var_type::i64;
        ASR::Variable_t *v = ASRUtils::EXPR2VAR(head.m_v);
        uint32_t end = m_loop_locals.at(&head);
        uint32_t step_local = end + 1;
        uint32_t remaining = end + 2;
        int64_t step = 0;
        bool step_known = ASRUtils::extract_value(
            ASRUtils::expr_value(head.m_increment), step);
        if (step_known && step == 0) {
            throw CodeGenError("a DO loop with a zero step reached the WASM "
                "backend", loc);
        }
        bool unit = step_known && (step == 1 || step == -1);
        auto constant = [&](int64_t c) {
            if (i64) m_wa.emit_i64_const(c);
            else m_wa.emit_i32_const(static_cast<int32_t>(c));
        };
        auto get_step = [&]() {
            if (step_known) {
                constant(step);
            } else {
                m_wa.emit_local_get(step_local);
            }
        };
        // Pushes `step > 0` when the sign of the step is not known.
        auto step_positive = [&]() {
            m_wa.emit_local_get(step_local);
            constant(0);
            if (i64) m_wa.emit_i64_gt_s(); else m_wa.emit_i32_gt_s();
        };
        auto sub = [&]() {
            if (i64) m_wa.emit_i64_sub(); else m_wa.emit_i32_sub();
        };

        auto loop = [&](int exit_lvl) {
            m_wa.emit_block([&]() {
                int done_lvl = m_wa.nest_lvl;
                int leave_lvl = exit_lvl < 0 ? done_lvl : exit_lvl;
                this->visit_expr(*head.m_start);
                this->visit_expr(*head.m_end);
                m_wa.emit_local_set(end);
                if (!step_known) {
                    this->visit_expr(*head.m_increment);
                    m_wa.emit_local_set(step_local);
                    m_wa.emit_local_get(step_local);
                    if (i64) m_wa.emit_i64_eqz(); else m_wa.emit_i32_eqz();
                    m_wa.emit_if_else([&]() {}, [&]() {
                        print_msg("Runtime error: zero step in a DO loop");
                        m_wa.emit_i32_const(1);
                        wasm_exit();
                    }, [&]() {});
                }
                emit_var_set(v);
                // No iteration unless the start is on the side of the end
                // that the step goes towards.
                auto compare = [&](bool up) {
                    emit_var_get(v);
                    m_wa.emit_local_get(end);
                    if (up && i64) {
                        m_wa.emit_i64_le_s();
                    } else if (up) {
                        m_wa.emit_i32_le_s();
                    } else if (i64) {
                        m_wa.emit_i64_ge_s();
                    } else {
                        m_wa.emit_i32_ge_s();
                    }
                };
                if (step_known) {
                    compare(step > 0);
                } else {
                    compare(true);
                    compare(false);
                    step_positive();
                    m_wa.emit_select();
                }
                m_wa.emit_i32_eqz();
                m_wa.emit_br_if(m_wa.nest_lvl - done_lvl);
                if (!unit) {
                    // remaining = |end - i| / |step|, without sign.
                    auto distance = [&](bool up) {
                        if (up) {
                            m_wa.emit_local_get(end);
                            emit_var_get(v);
                        } else {
                            emit_var_get(v);
                            m_wa.emit_local_get(end);
                        }
                        sub();
                    };
                    if (step_known) {
                        distance(step > 0);
                        constant(step > 0 ? step : -step);
                    } else {
                        distance(true);
                        distance(false);
                        step_positive();
                        m_wa.emit_select();
                        m_wa.emit_local_get(step_local);
                        constant(0);
                        m_wa.emit_local_get(step_local);
                        sub();
                        step_positive();
                        m_wa.emit_select();
                    }
                    if (i64) m_wa.emit_i64_div_u(); else m_wa.emit_i32_div_u();
                    m_wa.emit_local_set(remaining);
                }
                m_wa.emit_plain_loop([&]() {
                    int head_lvl = m_wa.nest_lvl;
                    m_wa.emit_block([&]() {
                        construct_frames.push_back({name, true, leave_lvl,
                            m_wa.nest_lvl});
                        body();
                        construct_frames.pop_back();
                    });
                    if (unit) {
                        // Whether this was the last iteration, before the
                        // index steps past the end.
                        emit_var_get(v);
                        m_wa.emit_local_get(end);
                        if (i64) m_wa.emit_i64_eq(); else m_wa.emit_i32_eq();
                    } else {
                        // Whether iterations are left, counting this one
                        // off.
                        m_wa.emit_local_get(remaining);
                        if (i64) m_wa.emit_i64_eqz(); else m_wa.emit_i32_eqz();
                        m_wa.emit_local_get(remaining);
                        constant(1);
                        sub();
                        m_wa.emit_local_set(remaining);
                    }
                    emit_var_get(v);
                    get_step();
                    if (i64) m_wa.emit_i64_add(); else m_wa.emit_i32_add();
                    emit_var_set(v);
                    m_wa.emit_i32_eqz();
                    m_wa.emit_br_if(m_wa.nest_lvl - head_lvl);
                });
            });
        };
        if (n_orelse == 0) {
            loop(-1);
            return;
        }
        m_wa.emit_block([&]() {
            loop(m_wa.nest_lvl);
            for (size_t i = 0; i < n_orelse; i++) {
                this->visit_stmt(*orelse[i]);
            }
        });
    }

    void visit_DoLoop(const ASR::DoLoop_t &x) {
        emit_counted_loop(x.m_head, x.m_name, [&]() {
            for (size_t i = 0; i < x.n_body; i++) {
                this->visit_stmt(*x.m_body[i]);
            }
        }, x.m_orelse, x.n_orelse, x.base.base.loc);
    }

    // A DO CONCURRENT runs its iterations in order, as nested loops over its
    // indices from the `h`-th on, the first index outermost.
    void emit_concurrent_loops(const ASR::DoConcurrentLoop_t &x, size_t h) {
        emit_counted_loop(x.m_head[h], nullptr, [&]() {
            if (h + 1 == x.n_head) {
                for (size_t i = 0; i < x.n_body; i++) {
                    this->visit_stmt(*x.m_body[i]);
                }
            } else {
                emit_concurrent_loops(x, h + 1);
            }
        }, nullptr, 0, x.base.base.loc);
    }

    void visit_DoConcurrentLoop(const ASR::DoConcurrentLoop_t &x) {
        LCOMPILERS_ASSERT(x.n_head > 0);
        emit_concurrent_loops(x, 0);
    }

    void visit_Assert(const ASR::Assert_t &x) {
        m_wa.emit_if_else([&](){
            this->visit_expr(*x.m_test);
        }, [&](){}, [&](){
            if (x.m_msg) {
                std::string msg =
                    ASR::down_cast<ASR::StringConstant_t>(x.m_msg)->m_s;
                print_msg("AssertionError: " + msg);
            } else {
                print_msg("AssertionError");
            }
            m_wa.emit_i32_const(1);  // non-zero exit code
            wasm_exit();
        });
    }

    void visit_TypeInquiry(const ASR::TypeInquiry_t &x) {
        this->visit_expr(*x.m_value);
    }

    void visit_DebugCheckArrayBounds(const ASR::DebugCheckArrayBounds_t& /*x*/) {
    }
};

Result<Vec<uint8_t>> asr_to_wasm_bytes_stream(ASR::TranslationUnit_t &asr,
                                              Allocator &al,
                                              diag::Diagnostics &diagnostics,
                                              CompilerOptions &co) {
    ASRToWASMVisitor v(al, diagnostics);

    co.po.always_run = true;
    std::vector<std::string> passes = {"init_expr", "global_init",
                "global_init_wire", "forall", "pass_array_by_data", "array_op",
                "implied_do_loops", "print_arr", "select_case",
                "nested_vars", "unused_functions", "intrinsic_function"};
    LCompilers::PassManager pass_manager;
    double cummulative_time_take_by_passes = 0.0;
    pass_manager.apply_passes(al, &asr, passes, co.po, diagnostics, cummulative_time_take_by_passes);
    if (diagnostics.has_error()) {
        return Error();
    }

#ifdef SHOW_ASR
    std::cout << LCompilers::pickle(asr, false /* use colors */, true /* indent */,
                        true /* with_intrinsic_modules */)
              << std::endl;
#endif
    try {
        v.visit_asr((ASR::asr_t &)asr);
    } catch (const CodeGenError &e) {
        diagnostics.diagnostics.push_back(e.d);
        return Error();
    }
    // A warning made an error fails code generation before any output
    if (diagnostics.apply_warning_controls(co.warning_controls) > 0) {
        return Error();
    }

    return v.m_wa.get_wasm();
}

Result<int> asr_to_wasm(ASR::TranslationUnit_t &asr, Allocator &al,
                        const std::string &filename, bool time_report,
                        diag::Diagnostics &diagnostics, CompilerOptions &co) {
    int64_t time_visit_asr = 0;
    int64_t time_save = 0;

    auto t1 = std::chrono::high_resolution_clock::now();
    Result<Vec<uint8_t>> wasm = asr_to_wasm_bytes_stream(asr, al, diagnostics, co);
    auto t2 = std::chrono::high_resolution_clock::now();
    time_visit_asr =
        std::chrono::duration_cast<std::chrono::milliseconds>(t2 - t1).count();
    if (!wasm.ok) {
        return wasm.error;
    }

    {
        auto t1 = std::chrono::high_resolution_clock::now();
        if (!wasm::save_bin(wasm.result, filename)) {
            diagnostics.add(diag::Diagnostic(
                "cannot write the output file '" + filename + "'",
                diag::Level::Error, diag::Stage::CodeGen));
            return Error();
        }
        auto t2 = std::chrono::high_resolution_clock::now();
        time_save =
            std::chrono::duration_cast<std::chrono::milliseconds>(t2 - t1)
                .count();
    }

    if (time_report) {
        std::cout << "Codegen Time report:" << std::endl;
        std::cout << "ASR -> wasm: " << std::setw(5) << time_visit_asr
                  << std::endl;
        std::cout << "Save:       " << std::setw(5) << time_save << std::endl;
        int64_t total = time_visit_asr + time_save;
        std::cout << "Total:      " << std::setw(5) << total << std::endl;
    }
    return 0;
}

}  // namespace LCompilers
