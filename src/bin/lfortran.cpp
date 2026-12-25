#include "libasr/utils.h"
#include <libasr/temp_dir.h>
#include <cctype>
#include <chrono>
#include <iostream>
#include <stdio.h>
#include <stdlib.h>
#include <filesystem>
#include <optional>
#include <queue>
#include <set>
#include <map>
#include <random>
#include <type_traits>
#include <unordered_map>
#include <unordered_set>
#include <vector>
#ifndef CLI11_HAS_FILESYSTEM
#define CLI11_HAS_FILESYSTEM 0
#endif // CLI11_HAS_FILESYSTEM
#include <bin/CLI11.hpp>
#include "cuda_link_helpers.h"
#include "emscripten_link_options.h"
#include <libasr/config.h>
#include "lld_linker.h"

#include <libasr/stacktrace.h>
#include <lfortran/parser/parser.h>
#include <lfortran/parser/preprocessor.h>
#include <lfortran/pickle.h>
#include <libasr/pickle.h>
#include <libasr/asr_text.h>
#include <lfortran/semantics/ast_to_asr.h>
#include <lfortran/mod_to_asr.h>
#include <libasr/codegen/asr_to_llvm.h>
#include <libasr/codegen/asr_to_cpp.h>
#include <libasr/codegen/asr_to_py.h>
#include <libasr/codegen/asr_to_x86.h>
#include <libasr/codegen/asr_to_wasm.h>
#include <lfortran/ast_to_src.h>
#include <lfortran/fortran_evaluator.h>
#include <lfortran/pipeline.h>
#include <libasr/codegen/evaluator.h>
#include <libasr/pass/pass_manager.h>
#include <libasr/pass/replace_for_all.h>
#include <libasr/pass/wrap_global_stmts.h>
#include <libasr/pass/replace_implied_do_loops.h>
#include <libasr/pass/replace_array_op.h>
#include <libasr/pass/replace_class_constructor.h>
#include <libasr/pass/replace_print_arr.h>
#include <libasr/pass/replace_where.h>
#include <libasr/pass/unused_functions.h>
#include <libasr/pass/replace_flip_sign.h>
#include <libasr/pass/replace_div_to_mul.h>
#include <libasr/pass/inline_function_calls.h>
#include <libasr/pass/dead_code_removal.h>
#include <libasr/pass/replace_sign_from_value.h>
#include <libasr/pass/unique_symbols.h>
#include <libasr/codegen/asr_to_metal.h>
#include <libasr/codegen/asr_to_cuda.h>
#include <libasr/asr_symbol_visitor.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/modfile.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/serialization.h>
#include <libasr/config.h>
#include <lfortran/fortran_kernel.h>
#include <libasr/string_utils.h>
#ifdef HAVE_LFORTRAN_LLVM
#include <llvm/Config/llvm-config.h>
#include <llvm/BinaryFormat/Magic.h>
#include <llvm/Object/Archive.h>
#include <llvm/Object/Binary.h>
#include <llvm/Object/COFF.h>
#include <llvm/Object/ELFObjectFile.h>
#include <llvm/Object/MachO.h>
#include <llvm/Object/ObjectFile.h>
#include <llvm/Object/Wasm.h>
#include <llvm/Support/Casting.h>
#include <llvm/Support/Error.h>
#include <llvm/Support/Unicode.h>
#endif
#include <lfortran/utils.h>
#include <lfortran/parser/parser.tab.hh>
#include <string>
#include <sstream>

#include <cpp-terminal/terminal.h>
#include <cpp-terminal/prompt0.h>

#include <bin/lfortran_accessor.h>
#include <bin/lfortran_command_line_parser.h>
#include <bin/lsp_cli.h>
#include <lfortran/jupyter.h>


#ifdef WITH_LSP
#include <server/lsp_specification.h>
#include <bin/language_server_interface.h>
#endif // WITH_LSP

#ifdef HAVE_BUILD_TO_WASM
    #include <emscripten/emscripten.h>
#endif

// ANSI color codes
#define RESET   "\033[0m"
#define BLUE    "\033[34m"   // Blue for non-[PASS] entries
#define GREEN   "\033[32m"   // Green for 'Total time'
#define YELLOW  "\033[33m"   // Yellow for 'Allocator usage of last chunk (MB)'
#define CYAN    "\033[36m"   // Cyan for 'Allocator chunks'
#define MAGENTA "\033[35m"   // Magenta for 'File reading' and 'Src -> ASR'
#define RED        "\033[31m"   // Red for 'Time taken by pass' and 'ASR -> ASR passes'

extern std::string lcompilers_unique_ID_separate_compilation;   // Used in naming unique symbols during separate compilation
extern std::string lcompilers_commandline_options;

namespace {

using LCompilers::endswith;
using LCompilers::CompilerOptions;
using LCompilers::read_file;
using LCompilers::read_file_ok;
using LCompilers::quote_path;
using LCompilers::driver_link_args;
using LCompilers::wasm_link_args;

namespace lcli = LCompilers::CommandLineInterface;

#ifdef WITH_LSP
namespace lsi = LCompilers::LLanguageServer::Interface;
#endif

enum Backend {
    llvm, c, cpp, x86, wasm, fortran, mlir, lean
};

// The private directory of the intermediate files of this invocation: the
// objects of a multi-file build, generated C, C++ and Fortran sources, and
// the GPU kernels and runtime of a link. It is created when first needed and
// removed with everything in it when main() returns, also after an error or
// an exception, when the process exits, or when it is ended by a signal.
constexpr const char *TEMP_DIR_PREFIX = "lfortran";
LCompilers::TempDir temp_dir(TEMP_DIR_PREFIX);
// The subdirectory of the files of a link, apart from the files named after
// the source files (`<name>.o`, `<name>.o.c`, ...): no source file can then
// replace one of them
constexpr const char *TEMP_LINK_DIR = "link";

// The unique compilation ID for this invocation of the compiler.
// Used in naming unique symbols during separate compilation.
const std::string LCOMPILERS_UNIQUE_ID = LCompilers::get_unique_ID();

void print_one_component(std::string component) {
    std::istringstream ss(component);
    std::string component_name;
    std::string time_value;

    // Extract component name and time
    std::getline(ss, component_name, ':');
    ss >> time_value;

    // Trim whitespace
    component_name.erase(component_name.find_last_not_of(" \t\n\r") + 1);
    component_name.erase(0, component_name.find_first_not_of(" \t\n\r"));

    bool is_pass = false;

    // Detect `[PASS]` and remove it
    if (component_name.find("[PASS]") == 0) {
        component_name = component_name.substr(6); // Remove '[PASS]'
        is_pass = true;
    }

    // Apply colors for key entries (minimal color scheme)
    if (component_name == "Total time") {
        std::cout << std::string(60, '-') << '\n';  // Add dashed line before 'Total time'
        std::cout << GREEN;
    } else if (component_name == "File reading" || component_name == "Src -> ASR" ||
               component_name == "ASR passes (total)" || component_name == "LLVM IR creation" ||
               component_name == "ASR -> mod" || component_name == "LLVM opt" ||
               component_name == "LLVM -> BIN" || component_name == "Linking time") {
        std::cout << CYAN;  // Phase headers in cyan
    }
    // All other entries (allocator info, [PASS] entries) use default white/reset color

    // Print in formatted table
    int indent_width = is_pass ? 4 : 0;  // Indent `[PASS]` components
    int name_width = 50 - indent_width;  // Adjust name column width

    if (time_value.empty()) {
        std::cout << std::string(indent_width, ' ')  // Print indentation
                  << std::left << component_name << RESET << '\n';
    } else {
        float time_float = std::stof(time_value);
        int time_width = 10;

        std::cout << std::string(indent_width, ' ')  // Print indentation
                  << std::left << std::setw(name_width) << component_name
                  << std::right << std::setw(time_width)
                  << std::fixed << std::setprecision(3) << time_float
                  << RESET << '\n';
    }
}


// Note: this function is case sensitive to the input string
void print_time_report(const std::vector<std::string>& vector_of_time_report) {
    // Categorize entries
    std::vector<std::string> allocator_entries;
    std::vector<std::string> pass_entries;
    std::string file_reading, src_to_asr, asr_to_mod, llvm_ir_creation,
                llvm_opt, llvm_to_bin, linking_time, total_time;

    for (const auto& entry : vector_of_time_report) {
        if (entry.find("Allocator usage of last chunk (MB)") != std::string::npos ||
            entry.find("Allocator chunks") != std::string::npos) {
            allocator_entries.push_back(entry);
        } else if (entry.find("[PASS]") != std::string::npos) {
            pass_entries.push_back(entry);
        } else if (entry.find("File reading") != std::string::npos) {
            file_reading = entry;
        } else if (entry.find("Src -> ASR") != std::string::npos) {
            src_to_asr = entry;
        } else if (entry.find("ASR -> mod") != std::string::npos) {
            asr_to_mod = entry;
        } else if (entry.find("LLVM IR creation") != std::string::npos) {
            llvm_ir_creation = entry;
        } else if (entry.find("LLVM opt") != std::string::npos) {
            llvm_opt = entry;
        } else if (entry.find("LLVM -> BIN") != std::string::npos) {
            llvm_to_bin = entry;
        } else if (entry.find("Linking time") != std::string::npos) {
            linking_time = entry;
        } else if (entry.find("Total time") != std::string::npos) {
            total_time = entry;
        }
        // Skip "ASR -> ASR passes" (old entry, replaced by calculated summary)
    }

    // Print allocator info first
    for (const auto& entry : allocator_entries) {
        print_one_component(entry);
    }

    // Calculate total time for ASR passes
    double asr_passes_total = 0.0;
    for (const auto& entry : pass_entries) {
        std::istringstream ss(entry);
        std::string name, time_str;
        std::getline(ss, name, ':');
        ss >> time_str;
        try {
            asr_passes_total += std::stof(time_str);
        } catch (...) {
            // Skip if parsing fails
        }
    }

    // Header
    std::cout << std::string(60, '-') << '\n';
    std::cout << std::left << std::setw(50) << "Component name"
              << std::right << std::setw(10) << "Time (ms)" << '\n';
    std::cout << std::string(60, '-') << '\n';

    // Print in sequential order
    if (!file_reading.empty()) print_one_component(file_reading);
    if (!src_to_asr.empty()) print_one_component(src_to_asr);

    // ASR passes section
    if (!pass_entries.empty()) {
        std::string summary = "ASR passes (total): " +
            std::to_string(static_cast<int>(asr_passes_total)) + "." +
            std::to_string(static_cast<int>((asr_passes_total - static_cast<int>(asr_passes_total)) * 1000)) + " ms";
        print_one_component(summary);
        for (const auto& entry : pass_entries) {
            print_one_component(entry);
        }
    }

    if (!asr_to_mod.empty()) print_one_component(asr_to_mod);
    if (!llvm_ir_creation.empty()) print_one_component(llvm_ir_creation);
    if (!llvm_opt.empty()) print_one_component(llvm_opt);
    if (!llvm_to_bin.empty()) print_one_component(llvm_to_bin);
    if (!linking_time.empty()) print_one_component(linking_time);

    // Total time adds its own separator line before it (in print_one_component)
    if (!total_time.empty()) print_one_component(total_time);
    std::cout << std::string(60, '-') << '\n';
}

#ifdef HAVE_LFORTRAN_LLVM

void section(const std::string &s)
{
    std::cout << color(LCompilers::style::bold) << color(LCompilers::fg::blue) << s << color(LCompilers::style::reset) << color(LCompilers::fg::reset) << std::endl;
}

// Used by the prompt to see if a cell is complete. The tokenizer's diagnostics
// are not printed: the kernel reports the cell's diagnostics when it compiles
// it, with its own options (a prompt that joined a kernel does not know
// whether it preprocesses the cell, for example).
int emit_tokens2(const std::string &input, std::vector<std::string>
    &tok_strings, std::vector<int> &toks, std::vector<LCompilers::LFortran::YYSTYPE>
    &stypes)
{
    // Overload for the case where we want all the token information to use
    // elsewhere
    // Src -> Tokens
    Allocator al(64*1024*1024);
    LCompilers::diag::Diagnostics diagnostics;
    auto res = LCompilers::LFortran::tokens(al, input, diagnostics, &stypes, nullptr, false);
    if (res.ok) {
        toks = res.result;
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }
    for (size_t i=0; i < toks.size(); i++) {
        tok_strings.push_back(LCompilers::LFortran::pickle(toks[i], stypes[i]));
        //std::cout << LFortran::pickle(toks[i], stypes[i]) << std::endl;
    }
    return 0;
}

bool determine_completeness(std::string command)
{
    // Determine if the statement is complete
    // Get the tokens
    bool complete;
    std::vector<int> toks;
    std::vector<LCompilers::LFortran::YYSTYPE> stypes;
    std::vector<std::string> token_strings;
    int tok_ret = emit_tokens2(command, token_strings, toks, stypes);
    // The token enumerators are in parser.tab.hh
    int do_blnc = 0;
    if (std::find(toks.begin(), toks.end(), KW_DO)!=toks.end()
        || std::find(toks.begin(), toks.end(), KW_DOWHILE)!=toks.end()) {
        // Statement contains do loop
        for (size_t i = 0; i < toks.size(); i++) {
            if (toks[i] == KW_DO || toks[i] == KW_DOWHILE) {
                do_blnc++;
            } else if (toks[i] == KW_END_DO || toks[i] == KW_ENDDO) {
                do_blnc--;
            }
        }
    }
    int sr_blnc = 0;
    if (std::find(toks.begin(), toks.end(), KW_SUBROUTINE)!=toks.end()) {
        // Statement contains subroutine
        for (size_t i = 0; i < toks.size(); i++) {
            if (toks[i] == KW_SUBROUTINE) {
                sr_blnc++;
            } else if (toks[i] == KW_END_SUBROUTINE
                    || toks[i] == KW_ENDSUBROUTINE) {
                sr_blnc--;
            }
        }
    }
    int fn_blnc = 0;
    if (std::find(toks.begin(), toks.end(), KW_FUNCTION)!=toks.end()) {
        // Statement contains function
        for (size_t i = 0; i < toks.size(); i++) {
            if (toks[i] == KW_FUNCTION) {
                fn_blnc++;
            } else if (toks[i] == KW_END_FUNCTION
                    || toks[i] == KW_ENDFUNCTION) {
                fn_blnc--;
            }
        }
    }
    int if_blnc = 0;
    size_t endif_loc = toks.size() - 1;
    // If statements need more involved checks due to the potential for deep
    // nesting of block and logical if's.
    if (std::find(toks.begin(), toks.end(), KW_IF)!=toks.end()) {
        // Statement contains if
        for (size_t i = 0; i < toks.size(); i++) {
            if (toks[i] == KW_IF) {
                if_blnc++;
                // Determine if this is a logical or block if by checking for
                // then token.
                // Block if balance is decremented on an end if token.
                // An apparent logical if is decremented arbitrarily since we
                // aren't checking syntax here.
                if (std::find(toks.begin() + i, toks.begin() + endif_loc,
                            KW_THEN)!=toks.begin() + endif_loc) {
                    // The statement contains block ifs, check for end if
                    for (size_t j = i+1; j < endif_loc; j++) {
                        if (toks[j] == KW_THEN) {
                            bool then_found = true;
                            for (size_t k = endif_loc; k > j; k--) {
                                if (toks[k] == KW_ENDIF || toks[k] ==
                                        KW_END_IF) {
                                    if_blnc--;
                                    // Make sure to not double count this end
                                    // if by not looping to this far again
                                    endif_loc = k - 1;
                                 }
                            }
                            if (then_found) {
                                // We hit a then and no end if so this must be
                                // incomplete
                                break;
                            }
                        } else if (toks[j] == KW_IF) {
                            // We've encountered another if before a then, so
                            // this appears to be a logical if in a statement
                            // with other block ifs.
                            if_blnc--;
                            break;
                        }
                    }
                } else {
                    // No associated then, assume logical if
                    if_blnc--;
                }
            }
        }
    }
    if (do_blnc > 0 || sr_blnc > 0 || fn_blnc > 0 || if_blnc > 0) {
        complete = false;
    } else {
        // If there are excess end statements just return error eventually
        complete = true;
    }
    if (tok_ret == 1) {
        // Tokenizer error, assume complete and return error eventually
        complete = true;
    }
    return complete;
}

// The prompt is a Jupyter client. Its cells run in the kernel of `connect`, a
// connection file, or else in a kernel it starts with its own `arguments`,
// which other clients can join.
int prompt(bool verbose, const std::string &connect,
    const std::vector<std::string> &arguments)
{
    std::cout << "Interactive Fortran. Experimental prototype, not ready for end users." << std::endl;
    std::string version = LFORTRAN_VERSION;
    std::cout << "LFortran version: " << version << std::endl;
    std::cout << "  * Use Ctrl-D to exit" << std::endl;
    std::cout << "  * Use Enter to submit" << std::endl;
    std::cout << "  * Use Alt-Enter or Ctrl-N to make a new line" << std::endl;
    std::cout << "    - Editing (Keys: Left, Right, Home, End, Backspace, Delete)" << std::endl;
    std::cout << "    - History (Keys: Up, Down)" << std::endl;

    // Before the line editor changes the terminal, which Ctrl-C restores
    LCompilers::LFortran::jupyter::handle_interrupt();
#ifndef _WIN32
    // READ input is read without blocking (Client::stdin_character).
    std::setvbuf(stdin, nullptr, _IONBF, 0);
#endif
    std::unique_ptr<LCompilers::LFortran::jupyter::Client> kernel;
    std::string connection_file = connect;
    try {
        if (connect.empty()) {
            // This prompt ends the kernel on the way out, including while
            // another client is connected.
            kernel = LCompilers::LFortran::jupyter::Client::start(
                LCompilers::binary_executable_path, arguments, connection_file);
        } else {
            kernel = std::make_unique<LCompilers::LFortran::jupyter::Client>(connect);
        }
    } catch (const std::runtime_error &error) {
        std::cerr << "error: " << error.what() << std::endl;
        return 1;
    }
    std::cout << "  * Others can join with `lfortran --connect " << connection_file
        << "`" << std::endl;

    std::vector<std::string> history;
    std::deque<char> pending_input;
    const LCompilers::LFortran::jupyter::Client::InputSource read_character = [&]() {
        if (pending_input.empty())
            return LCompilers::LFortran::jupyter::Client::stdin_character();
        const int c = static_cast<unsigned char>(pending_input.front());
        pending_input.pop_front();
        return c;
    };
    std::function<bool(std::string)> iscomplete = determine_completeness;
    const std::function<int(const std::string &)> character_width =
        [](const std::string &character) {
            return llvm::sys::unicode::columnWidthUTF8(character);
        };
    const PromptEvents events = [&](const PromptOutput &display) {
        using Result = LCompilers::LFortran::jupyter::Client::PollResult;
        switch (kernel->poll_others(display)) {
            case Result::none: return PromptEvent::none;
            case Result::updates: return PromptEvent::updates;
            case Result::disconnected: return PromptEvent::disconnected;
        }
        return PromptEvent::disconnected;
    };
    while (true) {
        std::string input;
        try {
            // The terminal is in raw mode only while a line is edited, so
            // that the cell can read the terminal as usual (#15284). The
            // editor reads Ctrl-C as a key there (not on Windows).
            Terminal term(true, true, &pending_input);
            input = prompt0(term, ">>> ", history, iscomplete, character_width, events);
        } catch (const PromptDisconnected &) {
            std::cerr << "error: the kernel has stopped" << std::endl;
            const int status = kernel->kernel_status(5000);
            return status >= 0 ? status : 1;
        } catch (const std::runtime_error &error) {
            std::cerr << "error: " << error.what() << std::endl;
            return 1;
        }
        // A READ ended by Ctrl-D in an earlier cell must not end later READs
        clearerr(stdin);
        // Ctrl-C discards the line being edited, as in IPython
        if (input.size() == 1 && input[0] == CTRL_KEY('c')) continue;
        if (input.size() == 1 && input[0] == CTRL_KEY('d')) {
            std::cout << std::endl;
            std::cout << "Exiting." << std::endl;
            return 0;
        }

        if (verbose) {
            section("Input:");
            std::cout << input << std::endl;
        }

        if (!kernel->execute(input, verbose, read_character)) {
            // A cell that ends the kernel, with STOP or ERROR STOP, ends the
            // prompt that started it with the kernel's exit status, as when
            // the prompt ran its cells itself.
            const int status = kernel->kernel_status(5000);
            if (status >= 0) return status;
            std::cerr << "error: the kernel has stopped" << std::endl;
            return 1;
        }
    }
    return 0;
}
#endif

int emit_prescan(const std::string &infile, CompilerOptions &compiler_options)
{
    std::string input = read_file_ok(infile);
    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::LocationManager lm;
    LCompilers::diag::Diagnostics diagnostics;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::Result<std::string> r = fe.get_prescan(input, lm, diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (!r.ok) {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }
    std::cout << r.result << std::endl;
    return 0;
}

int emit_tokens(const std::string &infile, bool line_numbers, CompilerOptions &compiler_options)
{
    std::string input = read_file_ok(infile);
    // Src -> Tokens
    Allocator al(64*1024*1024);
    std::vector<int> toks;
    std::vector<LCompilers::LFortran::YYSTYPE> stypes;
    std::vector<LCompilers::Location> locations;
    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::LocationManager lm;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::Result<std::string> prescan_res = fe.get_prescan(input, lm,
        diagnostics);
    if (!prescan_res.ok) {
        std::cerr << diagnostics.render(lm, compiler_options);
        return 1;
    }
    input = prescan_res.result;
    if (lm.files.back().out_start.empty()) {
        // Neither the C preprocessor nor the prescanner ran, so the tokens are
        // read from the original text.
        lm.init_simple(input);
    }
    auto res = LCompilers::LFortran::tokens(al, input, diagnostics, &stypes, &locations,
        compiler_options.fixed_form, compiler_options.continue_compilation,
        compiler_options.c_preprocessor, compiler_options.openmp);
    // A warning of the tokenizer that the warning controls promote fails it
    bool promoted = diagnostics.apply_warning_controls(
        compiler_options.warning_controls) > 0;
    std::cerr << diagnostics.render(lm, compiler_options);
    if (res.ok && !promoted) {
        toks = res.result;
        LCOMPILERS_ASSERT(toks.size() == stypes.size())
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }
    for (size_t i=0; i < toks.size(); i++) {
        std::cout << LCompilers::LFortran::pickle(toks[i], stypes[i]);
        if (line_numbers) {
            std::cout << " " << locations[i].first << ":" << locations[i].last;
        }
        std::cout << std::endl;
    }
    return 0;
}

int emit_ast(const std::string &infile, CompilerOptions &compiler_options)
{
    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::LocationManager lm;
    LCompilers::diag::Diagnostics diagnostics;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::Result<std::string> r = fe.get_ast(input, lm, diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (r.ok) {
        if (compiler_options.po.visualize) {
            return visualize_json(r.result, compiler_options.platform);
        }
        std::cout << r.result << std::endl;
        if (diagnostics.has_error()) {
            return 1;
        } else {
            return 0;
        }
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 2;
    }
}

int emit_ast_f90(const std::string &infile, CompilerOptions &compiler_options)
{
    std::string input = read_file_ok(infile);
    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::LocationManager lm;
    LCompilers::diag::Diagnostics diagnostics;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::Result<LCompilers::LFortran::AST::TranslationUnit_t*> r
            = fe.get_ast2(input, lm, diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (r.ok) {
        std::cout << LCompilers::LFortran::ast_to_src(*r.result,
            compiler_options.use_colors);
        return 0;
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 2;
    }
}

int format(const std::string &infile, bool inplace, bool color, int indent,
    bool indent_unit, CompilerOptions &compiler_options)
{
    std::string input = read_file_ok(infile);
    LCompilers::LLanguageServer::LFortranAccessor lfortran_accessor;

    if (inplace) color = false;
    LCompilers::Result<std::string> result = lfortran_accessor.format(
        infile, input, compiler_options, color, indent, indent_unit
    );

    if (!result.ok) {
        return 2;
    }

    std::string &source = result.result;
    if (inplace) {
        std::ofstream out;
        out.open(infile);
        out << source;
    } else {
        std::cout << source;
    }

    return 0;
}

int python_wrapper(const std::string &infile, std::string array_order,
    CompilerOptions &compiler_options)
{

    bool c_order = (0==array_order.compare("c"));

    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::ASR::TranslationUnit_t* asr;

    // Src -> AST -> ASR
    LCompilers::LocationManager lm;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::Result<LCompilers::ASR::TranslationUnit_t*>
        result = fe.get_asr2(input, lm, diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (result.ok && !diagnostics.has_error()) {
        asr = result.result;
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }

    // figure out pyx and pxd filenames
    auto prefix = infile.substr(0,infile.rfind('.'));
    auto chdr_fname = prefix + ".h";
    auto pxd_fname = prefix  + "_pxd.pxd"; // the "_pxd" is an ugly hack, see comment in asr_to_py.cpp
    auto pyx_fname = prefix  + ".pyx";

    // The ASR to Python converter needs to know the name of the .h file that will be written,
    // but needs all path information stripped off - just the filename.
    auto chdr_fname_forcodegen = chdr_fname;
    {
        // Find last ocurrence of \ or /, and delete everything up to that point.
        auto pos_windows = chdr_fname_forcodegen.rfind('\\');
        auto pos_other = chdr_fname_forcodegen.rfind('/');
        auto lastpos = std::max( (pos_windows == std::string::npos ? 0 : pos_windows) ,
                                 (pos_other   == std::string::npos ? 0 : pos_other) );
        if (lastpos > 0UL) chdr_fname_forcodegen.erase(0,lastpos+1);
    }

    // ASR -> (C header file, Cython pxd file, Cython pyx file)
    std::string c_h, pxd, pyx;
    std::tie(c_h, pxd, pyx) = LCompilers::asr_to_py(*asr, c_order, chdr_fname_forcodegen);


    // save generated outputs to files.
    std::ofstream(chdr_fname) << c_h;
    std::ofstream(pxd_fname)  << pxd;
    std::ofstream(pyx_fname)  << pyx;

    return 0;
}

[[maybe_unused]] int run_parser_and_semantics(const std::string &infile,
    CompilerOptions &compiler_options)
{
    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::LocationManager lm;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::Result<LCompilers::ASR::TranslationUnit_t*>
        r = fe.get_asr2(input, lm, diagnostics);
    bool has_error_w_cc = compiler_options.continue_compilation && diagnostics.has_error();
    std::cerr << diagnostics.render(lm, compiler_options);
    if (!r.ok) {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 2;
    }
    return has_error_w_cc;
}

int verify_asr_input(const std::string &infile,
        CompilerOptions &compiler_options)
{
    std::string input = read_file_ok(infile);
    Allocator al(64*1024*1024);
    LCompilers::LocationManager lm;
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::Result<LCompilers::ASR::TranslationUnit_t*> result =
        LCompilers::asr_from_text(
            al, input, infile, lm, diagnostics);
    if (!result.ok) {
        std::cerr << diagnostics.render(lm, compiler_options);
        return 2;
    }

    LCompilers::ASRVerifyOptions verify_options;
    verify_options.check_external = true;
    verify_options.require_main_program = true;
    bool verified = LCompilers::asr_verify(
        *result.result, verify_options, diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    return verified ? 0 : 1;
}

int emit_asr_from_tu(LCompilers::ASR::TranslationUnit_t *asr,
    LCompilers::LocationManager &lm,
    LCompilers::PassManager &pass_manager,
    CompilerOptions &compiler_options,
    bool has_error_w_cc)
{
    Allocator al(64*1024*1024);
    compiler_options.po.always_run = true;
    compiler_options.po.run_fun = "f";

    LCompilers::diag::Diagnostics diagnostics;
    pass_manager.apply_passes(al, asr, compiler_options.po, diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (diagnostics.has_error()) {
        return 1;
    }
    if (compiler_options.po.tree) {
        std::cout << LCompilers::pickle_tree(*asr,
            compiler_options.use_colors, compiler_options.po.with_intrinsic_mods) << std::endl;
    } else if (compiler_options.po.json) {
        std::cout << LCompilers::pickle_json(*asr, lm, compiler_options.po.no_loc, compiler_options.po.with_intrinsic_mods) << std::endl;
    } else if (compiler_options.po.visualize) {
        std::string astr_data_json = LCompilers::pickle_json(*asr, lm, compiler_options.po.no_loc, compiler_options.po.with_intrinsic_mods);
        return visualize_json(astr_data_json, compiler_options.platform);
    } else {
        if (compiler_options.po.clojure) {
            LCompilers::ASRTextOptions text_options;
            text_options.form = compiler_options.po.no_member_names
                ? LCompilers::ASRTextForm::Positional
                : LCompilers::ASRTextForm::Named;
            text_options.indent = compiler_options.indent;
            std::cout << LCompilers::asr_to_text(*asr, text_options) << std::endl;
        } else {
            std::cout << LCompilers::pickle(*asr,
                compiler_options.use_colors, compiler_options.indent,
                compiler_options.po.with_intrinsic_mods, false) << std::endl;
        }
    }
    return has_error_w_cc;
}

[[maybe_unused]] int emit_asr(const std::string &infile,
    LCompilers::PassManager& pass_manager,
    CompilerOptions &compiler_options, bool from_asr=false)
{
    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    Allocator asr_text_allocator(64*1024*1024);
    LCompilers::LocationManager lm;
    if (!from_asr) {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::Result<LCompilers::ASR::TranslationUnit_t*>
        r = LCompilers::load_input_asr(input, infile, from_asr, asr_text_allocator,
            fe, lm, diagnostics);
    bool has_error_w_cc = compiler_options.continue_compilation && diagnostics.has_error();
    std::cerr << diagnostics.render(lm, compiler_options);
    if (!r.ok) {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 2;
    }
    if ( compiler_options.lookup_name ) {
        // TODO: output in any format we want, right now just print normal ASR.
        // convert string to uint16_t
        uint16_t l = std::stoi(compiler_options.line);
        uint16_t c = std::stoi(compiler_options.column);
        uint32_t input_pos = LCompilers::LFortran::source_offset(
            lm.linecol_to_pos(l, c));
        uint32_t output_pos = lm.input_to_output_pos(input_pos, false);
        LCompilers::ASR::asr_t* asr = fe.handle_lookup_name(r.result, output_pos);
        if (compiler_options.po.clojure) {
            LCompilers::ASRTextOptions text_options;
            text_options.form = compiler_options.po.no_member_names
                ? LCompilers::ASRTextForm::Positional
                : LCompilers::ASRTextForm::Named;
            text_options.indent = compiler_options.indent;
            std::cout << LCompilers::asr_to_text(*asr, text_options) << std::endl;
        } else {
            std::cout << LCompilers::pickle(*asr,
                compiler_options.use_colors, compiler_options.indent,
                compiler_options.po.with_intrinsic_mods, false) << std::endl;
        }
        return 0;
    }
    return emit_asr_from_tu(r.result, lm, pass_manager, compiler_options,
        has_error_w_cc);
}

int emit_cpp(const std::string &infile, CompilerOptions &compiler_options)
{
    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::LocationManager lm;
    LCompilers::diag::Diagnostics diagnostics;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::Result<std::string> cpp = fe.get_cpp(input, lm, diagnostics, 1);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (cpp.ok) {
        std::cout << cpp.result;
        return 0;
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }
}

int emit_c(const std::string &infile,
    LCompilers::PassManager& pass_manager, CompilerOptions &compiler_options)
{
    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::LocationManager lm;
    LCompilers::diag::Diagnostics diagnostics;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::Result<LCompilers::ASR::TranslationUnit_t*>
        r = fe.get_asr2(input, lm, diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (!r.ok) {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 2;
    }
    diagnostics.diagnostics.clear();
    LCompilers::ASR::TranslationUnit_t* asr = r.result;

    LCompilers::Result<std::string> c_result = fe.get_c3(*asr, diagnostics,
                                                pass_manager, 1);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (c_result.ok) {
        std::cout << c_result.result;
        return 0;
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }
}

int emit_gpu_kernel_source(const std::string &infile,
    LCompilers::PassManager& pass_manager, CompilerOptions &compiler_options)
{
    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::LocationManager lm;
    LCompilers::diag::Diagnostics diagnostics;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::Result<LCompilers::ASR::TranslationUnit_t*>
        r = fe.get_asr2(input, lm, diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (!r.ok) {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 2;
    }
    diagnostics.diagnostics.clear();
    LCompilers::ASR::TranslationUnit_t* asr = r.result;

    LCompilers::Result<std::string> gpu_result
        = fe.get_gpu_kernel_source(*asr, diagnostics, pass_manager);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (gpu_result.ok) {
        std::cout << gpu_result.result;
        return 0;
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }
}

int emit_julia(const std::string &infile, CompilerOptions &compiler_options)
{
    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::LocationManager lm;
    LCompilers::diag::Diagnostics diagnostics;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::Result<std::string> julia = fe.get_julia(input, lm, diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (julia.ok) {
        std::cout << julia.result;
        return 0;
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }
}

int emit_lean_exec(const std::string &infile, const std::string &outfile,
        bool to_file, CompilerOptions &compiler_options)
{
    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::LocationManager lm;
    LCompilers::diag::Diagnostics diagnostics;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::Result<std::string> lean = fe.get_lean_exec(input, lm, diagnostics,
        std::filesystem::path(infile).filename().string());
    std::cerr << diagnostics.render(lm, compiler_options);
    if (!lean.ok) {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }
    if (!to_file) {
        std::cout << lean.result;
        return 0;
    }
    std::ofstream out(outfile);
    if (!out) {
        std::cerr << "error: could not write '" << outfile << "'\n";
        return 1;
    }
    out << lean.result;
    return 0;
}

int emit_lean(const std::string &infile, CompilerOptions &compiler_options)
{
    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::LocationManager lm;
    LCompilers::diag::Diagnostics diagnostics;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::Result<std::string> lean = fe.get_lean(input, lm, diagnostics,
        std::filesystem::path(infile).filename().string());
    std::cerr << diagnostics.render(lm, compiler_options);
    if (lean.ok) {
        std::cout << lean.result;
        return 0;
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }
}

int emit_fortran(const std::string &infile, LCompilers::PassManager& pass_manager, CompilerOptions &compiler_options) {
    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::LocationManager lm;
    LCompilers::diag::Diagnostics diagnostics;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::Result<std::string> src = fe.get_fortran(input, lm, diagnostics, pass_manager);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (src.ok) {
        std::cout << src.result;
        return compiler_options.continue_compilation && diagnostics.has_error();
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }
}

int dump_all_passes_from_tu(LCompilers::ASR::TranslationUnit_t *asr,
        LCompilers::LocationManager &lm,
        CompilerOptions &compiler_options,
        LCompilers::PassManager &pass_manager) {
    Allocator al(64*1024*1024);
    compiler_options.po.always_run = true;
    compiler_options.po.run_fun = "f";
    LCompilers::diag::Diagnostics pass_diag;
    pass_manager.dump_all_passes(al, asr, compiler_options.po, pass_diag, lm);
    std::cerr << pass_diag.render(lm, compiler_options);
    if (pass_diag.has_error()) return 1;

    if (compiler_options.gpu_backend == "metal") {
        LCompilers::diag::Diagnostics metal_diag;
        LCompilers::Result<std::string> metal_res =
            LCompilers::asr_to_metal(al, *asr, metal_diag, compiler_options);
        if (metal_res.ok) {
            std::ofstream outfile("pass_metal_codegen.metal");
            outfile << metal_res.result << "\n";
            outfile.close();
        } else {
            std::cerr << metal_diag.render(lm, compiler_options);
            std::cerr << "Metal code generation failed.\n";
        }
    }
    if (compiler_options.gpu_backend == "cuda") {
        LCompilers::diag::Diagnostics cuda_diag;
        LCompilers::Result<std::string> cuda_res =
            LCompilers::asr_to_cuda(al, *asr, cuda_diag, compiler_options);
        if (cuda_res.ok) {
            std::ofstream outfile("pass_cuda_codegen.cu");
            outfile << cuda_res.result << "\n";
            outfile.close();
        } else {
            std::cerr << cuda_diag.render(lm, compiler_options);
            std::cerr << "CUDA code generation failed.\n";
        }
    }
    return 0;
}

int dump_all_passes(const std::string &infile, CompilerOptions &compiler_options,
                        LCompilers::PassManager &pass_manager) {
    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::LocationManager lm;
    LCompilers::diag::Diagnostics diagnostics;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }

    LCompilers::Result<LCompilers::ASR::TranslationUnit_t*> asr = fe.get_asr2(input, lm, diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (asr.ok) {
        return dump_all_passes_from_tu(asr.result, lm, compiler_options, pass_manager);
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }
}

int save_mod_files(const LCompilers::ASR::TranslationUnit_t &u,
    const LCompilers::CompilerOptions &compiler_options,
    LCompilers::LocationManager lm)
{
    for (auto &item : u.m_symtab->get_scope()) {
        if (LCompilers::ASR::is_a<LCompilers::ASR::Module_t>(*item.second)) {
            LCompilers::ASR::Module_t *m = LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(item.second);

            // Do not save modfiles for modules that were already loaded
            // from modfiles (as full ASR)
            if (m->m_loaded_from_mod) continue;

            Allocator al(4*1024);
            LCompilers::SymbolTable *symtab =
                al.make_new<LCompilers::SymbolTable>(nullptr);
            symtab->add_symbol(std::string(m->m_name), item.second);
            LCompilers::SymbolTable *orig_symtab = m->m_symtab->parent;
            m->m_symtab->parent = symtab;

            LCompilers::Location loc;
            LCompilers::ASR::asr_t *asr = LCompilers::ASR::make_TranslationUnit_t(al, loc,
                symtab, nullptr, 0, nullptr);
            LCompilers::ASR::TranslationUnit_t *tu =
                LCompilers::ASR::down_cast2<LCompilers::ASR::TranslationUnit_t>(asr);
            LCompilers::diag::Diagnostics diagnostics;
            LCOMPILERS_ASSERT(LCompilers::asr_verify(*tu, true, diagnostics));

            bool omit_function_bodies = compiler_options.po.separate_compilation
                && !compiler_options.po.gpu_offload_metal
                && !compiler_options.po.gpu_offload_cuda
                && !compiler_options.po.gpu_offload_hip
                && !m->m_intrinsic
                && !m->m_has_submodules
                && !m->m_parent_module;
            LCompilers::LocationManager mod_lm = lm;
            uint32_t loc_offset = 0;
            uint32_t loc_end = 0;
            if (lm.files.size() > 1 && !lm.file_ends.empty()) {
                uint32_t pos = m->base.base.loc.first;
                uint32_t idx = LCompilers::bisection(lm.file_ends, pos);
                if (idx != 0 && idx >= lm.file_ends.size()) {
                    idx = static_cast<uint32_t>(lm.file_ends.size() - 1);
                }
                if (idx < lm.files.size()) {
                    loc_offset = (idx > 0) ? lm.file_ends[idx - 1] : 0;
                    loc_end = (idx < lm.file_ends.size()) ? lm.file_ends[idx] : 0;
                    LCompilers::LocationManager::FileLocations fl = lm.files[idx];
                    for (uint32_t &p : fl.out_start) {
                        p = (p >= loc_offset) ? (p - loc_offset) : 0;
                    }
                    mod_lm.files.clear();
                    mod_lm.file_ends.clear();
                    mod_lm.files.push_back(std::move(fl));
                    if (loc_end >= loc_offset) {
                        mod_lm.file_ends.push_back(loc_end - loc_offset);
                    }
                }
            }
            std::string modfile_binary = LCompilers::save_modfile(
                *tu, mod_lm, omit_function_bodies, loc_offset, loc_end);

            m->m_symtab->parent = orig_symtab;

            LCOMPILERS_ASSERT(LCompilers::asr_verify(u, true, diagnostics));

            std::string modfile_name;
            if (!m->m_parent_module) {
                modfile_name = std::string(m->m_name) + ".mod";
            } else {
                modfile_name = std::string(m->m_name) + ".smod";
            }

            std::filesystem::path filename { modfile_name };
            std::filesystem::path fullpath = compiler_options.po.mod_files_dir / filename;
            {
                std::filesystem::path tmppath = fullpath;
                tmppath += ".tmp." + LCOMPILERS_UNIQUE_ID;
                {
                    std::ofstream out(tmppath, std::ofstream::out | std::ofstream::binary);
                    out << modfile_binary;
                }
                std::error_code ec;
                std::filesystem::rename(tmppath, fullpath, ec);
                if (ec) {
                    std::filesystem::remove(tmppath, ec);
                    std::ofstream out(fullpath, std::ofstream::out | std::ofstream::binary);
                    out << modfile_binary;
                }
            }

            // Create an empty modfile for submodules using submodule name to satisfy CMAKE condition.
            if (m->m_parent_module) {
                std::string submod_name = m->m_name;
                auto at_pos = submod_name.rfind('@');
                if (at_pos != std::string::npos) {
                    submod_name = submod_name.substr(at_pos + 1);
                }
                std::filesystem::path emptyfile_filename { submod_name + ".mod" };
                std::filesystem::path emptyfile_fullpath = compiler_options.po.mod_files_dir / emptyfile_filename;
                if (!std::filesystem::exists(emptyfile_fullpath)) {
                    std::ofstream emptyfile_out(emptyfile_fullpath);
                }
            }
        }
    }
    return 0;
}

#ifdef HAVE_LFORTRAN_MLIR
int handle_mlir(const std::string &infile,
        const std::string &outfile,
        CompilerOptions &compiler_options,
        bool emit_mlir, bool emit_llvm) {
    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::ASR::TranslationUnit_t* asr;

    // Src -> AST -> ASR
    LCompilers::LocationManager lm;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::Result<LCompilers::ASR::TranslationUnit_t*>
        result = fe.get_asr2(input, lm, diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    // With --continue-compilation, the ASR is returned despite errors; no
    // object file may be written from it.
    if (result.ok && (emit_mlir || emit_llvm || !diagnostics.has_error())) {
        asr = result.result;
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }

    // ASR -> MLIR -> LLVM
    LCompilers::LLVMEvaluator e(compiler_options);
    std::unique_ptr<LCompilers::MLIRModule> m;
    diagnostics.diagnostics.clear();
    LCompilers::Result<std::unique_ptr<LCompilers::MLIRModule>>
        res = fe.get_mlir(*(LCompilers::ASR::asr_t *)asr, diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (res.ok) {
        m = std::move(res.result);
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 2;
    }
    if (emit_mlir) {
        std::cout << m->mlir_str();
    } else if (emit_llvm) {
        std::cout << m->llvm_str();
    } else {
        // LLVM -> Machine code (saves to an object file)
        e.save_object_file(*(m->llvm_m), outfile);
    }
    return 0;
}
#endif // HAVE_LFORTRAN_MLIR

#ifdef HAVE_LFORTRAN_LLVM

int emit_llvm(const std::string &infile, LCompilers::PassManager& pass_manager,
              CompilerOptions &compiler_options, bool from_asr=false)
{
    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    Allocator asr_text_allocator(64*1024*1024);
    LCompilers::LocationManager lm;
    if (!from_asr) {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::Result<LCompilers::ASR::TranslationUnit_t*> asr =
        LCompilers::load_input_asr(input, infile, from_asr, asr_text_allocator,
            fe, lm, diagnostics);
    if (!asr.ok) {
        std::cerr << diagnostics.render(lm, compiler_options);
        return 1;
    }
    LCompilers::Result<std::unique_ptr<LCompilers::LLVMModule>> llvm =
        fe.get_llvm3(*asr.result, pass_manager, diagnostics, lm, infile,
            nullptr);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (llvm.ok) {
        std::cout << llvm.result->str();
        return compiler_options.continue_compilation && diagnostics.has_error();
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }
}

int emit_asm(const std::string &infile, LCompilers::PassManager& pass_manager,
             CompilerOptions &compiler_options)
{
    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::LocationManager lm;
    LCompilers::diag::Diagnostics diagnostics;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::Result<std::string> r = fe.get_asm(input, lm, pass_manager,
        diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (r.ok) {
        std::cout << r.result;
        return 0;
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }
}

LCompilers::ASRObjectEmbedConfig lfortran_asr_embed_config() {
    return LCompilers::ASRObjectEmbedConfig{
        /*module_name=*/"lfortran_asr",
        /*elf_section_name=*/".lfortran_asr",
        /*macho_section_name=*/"__DATA,__lfortran_asr",
        /*coff_section_name=*/".lfrtasr",
        /*payload_symbol_name=*/"__lfortran_asr_payload",
        /*guard_symbol_name=*/
            "__lfortran_monolithic_object_must_be_linked_with_lfortran_or_compiled_with_separate_compilation",
        /*guard_ref_name=*/"__lfortran_asr_guard_ref",
    };
}

int compile_src_to_object_file(const std::string &infile,
        const std::string &outfile,
        bool time_report,
        bool assembly,
        CompilerOptions &compiler_options,
        LCompilers::PassManager& lpm,
        bool arg_c,
        bool *found_main,
        bool from_asr=false,
        const LCompilers::ASRObjectCompileOptions *asr_compile_opts=nullptr)
{
    int64_t time_file_read=0;
    int64_t time_src_to_asr=0;
    int64_t time_save_mod=0;
    int64_t time_opt=0;
    int64_t time_llvm_to_bin=0;

    auto t1 = std::chrono::high_resolution_clock::now();
    std::string input = read_file_ok(infile);
    auto t2 = std::chrono::high_resolution_clock::now();
    time_file_read = std::chrono::duration_cast<std::chrono::microseconds>(t2 - t1).count();

    LCompilers::FortranEvaluator fe(compiler_options);
    Allocator asr_text_allocator(64*1024*1024);
    LCompilers::ASR::TranslationUnit_t* asr;


    // Src -> AST -> ASR
    LCompilers::LocationManager lm;

    if (!from_asr) {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::diag::Diagnostics diagnostics;
    t1 = std::chrono::high_resolution_clock::now();
    LCompilers::Result<LCompilers::ASR::TranslationUnit_t*>
        result = LCompilers::load_input_asr(input, infile, from_asr,
            asr_text_allocator, fe, lm, diagnostics,
            from_asr && found_main != nullptr);
    t2 = std::chrono::high_resolution_clock::now();
    lcompilers_unique_ID_separate_compilation = compiler_options.separate_compilation ? LCOMPILERS_UNIQUE_ID : "";

    time_src_to_asr = std::chrono::duration_cast<std::chrono::microseconds>(t2 - t1).count();
    std::cerr << diagnostics.render(lm, compiler_options);
    // With --continue-compilation, the ASR is returned despite errors; no
    // .mod or object file may be written from it.
    if (result.ok && !diagnostics.has_error()) {
        asr = result.result;
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }

    // Save .mod files generated from Fortran source.
    if (!from_asr) {
        t1 = std::chrono::high_resolution_clock::now();
        int err = save_mod_files(*asr, compiler_options, lm);
        t2 = std::chrono::high_resolution_clock::now();
        time_save_mod = std::chrono::duration_cast<std::chrono::microseconds>(t2 - t1).count();
        if (err) return err;
    }

    // In monolithic `-c` mode (non-assembly, non-from-asr), defer ASR passes
    // and native codegen to link time by embedding the file's manifest and
    // filtered pre-pass ASR inside a `.lfortran_asr` section of the target `.o`.
    if (arg_c && !assembly && !compiler_options.separate_compilation && !from_asr) {
        if (compiler_options.emit_debug_info) {
#ifndef HAVE_RUNTIME_STACKTRACE
            diagnostics.diagnostics.clear();
            diagnostics.add(LCompilers::diag::Diagnostic(
                "The `runtime stacktrace` is not enabled. To get the stack traces "
                "or debugging information, please re-build LFortran with "
                "`-DWITH_RUNTIME_STACKTRACE=yes`",
                LCompilers::diag::Level::Error,
                LCompilers::diag::Stage::Semantic, {}));
            std::cerr << diagnostics.render(lm, compiler_options);
            return 1;
#endif
        }
        t1 = std::chrono::high_resolution_clock::now();
        LCompilers::ASRObjectCompileOptions default_compile_opts;
        std::string payload = LCompilers::save_asr_object_payload(*asr, lm, 1,
            asr_compile_opts ? *asr_compile_opts : default_compile_opts);
        // When GPU offloading is requested during `-c`, validate the GPU ASR
        // pass pipeline on the unit (after serializing the unmodified pre-pass
        // payload above) so offload diagnostics and exit status 5 are reported
        // at compile time without writing an object file on failure.
        if (compiler_options.po.gpu_offload_metal || compiler_options.po.gpu_offload_cuda) {
            diagnostics.diagnostics.clear();
            if (!lpm.has_user_defined_passes()) {
                lpm.use_default_passes();
            }
            LCompilers::PassOptions val_po = compiler_options.po;
            val_po.skip_bodies_defined_elsewhere = true;
            lpm.rtlib = compiler_options.rtlib;
            lpm.apply_passes(fe.get_al(), asr, val_po, diagnostics);
            bool has_err = diagnostics.has_error()
                || diagnostics.apply_warning_controls(
                    compiler_options.warning_controls) > 0;
            std::cerr << diagnostics.render(lm, compiler_options);
            if (has_err) {
                return 5;
            }
        }
        LCompilers::LLVMEvaluator e(compiler_options);
        e.create_asr_object_file(outfile, payload, lfortran_asr_embed_config());
        t2 = std::chrono::high_resolution_clock::now();
        time_llvm_to_bin = std::chrono::duration_cast<std::chrono::microseconds>(t2 - t1).count();
        if (time_report) {
            std::string message;
            message = "Allocator usage of last chunk (MB): " +
                std::to_string(fe.get_al().size_current() / (1024. * 1024));
            compiler_options.po.vector_of_time_report.push_back(message);
            message = "Allocator chunks: " + std::to_string(fe.get_al().num_chunks());
            compiler_options.po.vector_of_time_report.push_back(message);
            message = "File reading: " + std::to_string(time_file_read / 1000) + "." + std::to_string(time_file_read % 1000) + " ms";
            compiler_options.po.vector_of_time_report.push_back(message);
            message = "Src -> ASR:  " + std::to_string(time_src_to_asr / 1000) + "." + std::to_string(time_src_to_asr % 1000) + " ms";
            compiler_options.po.vector_of_time_report.push_back(message);
            message = "ASR -> mod:  " + std::to_string(time_save_mod / 1000) + "." + std::to_string(time_save_mod % 1000) + " ms";
            compiler_options.po.vector_of_time_report.push_back(message);
            message = "LLVM -> BIN: " + std::to_string(time_llvm_to_bin / 1000) + "." + std::to_string(time_llvm_to_bin % 1000) + " ms";
            compiler_options.po.vector_of_time_report.push_back(message);
        }
        return 0;
    }

    if (!compiler_options.separate_compilation
        && !arg_c && !assembly
        && !LCompilers::ASRUtils::main_program_present(*asr)) {
        diagnostics.add(LCompilers::diag::Diagnostic(
            "no main program found; cannot build an executable. "
            "To compile this file as a library, use the `-c` option.",
            LCompilers::diag::Level::Error,
            LCompilers::diag::Stage::Semantic, {})
        );
        std::cerr << diagnostics.render(lm, compiler_options);
        return 1;
    }
    if (found_main && LCompilers::ASRUtils::main_program_present(*asr)) {
        *found_main = true;
    }

    diagnostics.diagnostics.clear();
    LCompilers::ASRObjectResult pipeline_result =
        LCompilers::compile_asr_to_object(
            *asr, infile, outfile, assembly, compiler_options, lpm,
            fe, lm, diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (!pipeline_result.ok) {
        return pipeline_result.status;
    }
    time_opt = pipeline_result.optimization_time_us;
    time_llvm_to_bin = pipeline_result.object_time_us;


    if (time_report) {
        std::string message = "";
        message = "Allocator usage of last chunk (MB): " +
            std::to_string(fe.get_al().size_current() / (1024. * 1024));
        compiler_options.po.vector_of_time_report.push_back(message);
        message = "Allocator chunks: " + std::to_string(fe.get_al().num_chunks());
        compiler_options.po.vector_of_time_report.push_back(message);
        message = "File reading: " + std::to_string(time_file_read / 1000) + "." + std::to_string(time_file_read % 1000) + " ms";
        compiler_options.po.vector_of_time_report.push_back(message);
        message = "Src -> ASR:  " + std::to_string(time_src_to_asr / 1000) + "." + std::to_string(time_src_to_asr % 1000) + " ms";
        compiler_options.po.vector_of_time_report.push_back(message);
        message = "ASR -> mod:  " + std::to_string(time_save_mod / 1000) + "." + std::to_string(time_save_mod % 1000) + " ms";
        compiler_options.po.vector_of_time_report.push_back(message);
        message = "LLVM opt:    " + std::to_string(time_opt / 1000) + "." + std::to_string(time_opt % 1000) + " ms";
        compiler_options.po.vector_of_time_report.push_back(message);
        message = "LLVM -> BIN: " + std::to_string(time_llvm_to_bin / 1000) + "." + std::to_string(time_llvm_to_bin % 1000) + " ms";
        compiler_options.po.vector_of_time_report.push_back(message);
    }

    return 0;
}

int compile_llvm_to_object_file(const std::string& infile,
                                const std::string& outfile,
                                CompilerOptions& compiler_options)
{
    std::string input = read_file_ok(infile);
    LCompilers::LLVMEvaluator e(compiler_options);

    std::unique_ptr<LCompilers::LLVMModule> m = e.parse_module2(input, infile);
    e.save_object_file(*(m->m_m), outfile);

    return 0;
}

int compile_to_assembly_file(const std::string &infile,
    const std::string &outfile, bool time_report, CompilerOptions &compiler_options,
    LCompilers::PassManager& lpm, bool from_asr=false)
{
    return compile_src_to_object_file(infile, outfile, time_report, true,
        compiler_options, lpm, false, nullptr, from_asr);
}
#endif // HAVE_LFORTRAN_LLVM


int emit_wat(const std::string &infile, CompilerOptions &compiler_options)
{
    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::LocationManager lm;
    LCompilers::diag::Diagnostics diagnostics;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::Result<std::string> r = fe.get_wat(input, lm, diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (r.ok) {
        std::cout << r.result;
        return 0;
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }
}

int compile_to_binary_x86(const std::string &infile, const std::string &outfile,
        bool time_report,
        CompilerOptions &compiler_options)
{
    int64_t time_file_read=0;
    int64_t time_src_to_ast=0;
    int64_t time_ast_to_asr=0;
    int64_t time_asr_to_x86=0;

    std::string input;
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::FortranEvaluator fe(compiler_options);
    Allocator al(64*1024*1024); // Allocate 64 MB
    LCompilers::LFortran::AST::TranslationUnit_t* ast;
    LCompilers::ASR::TranslationUnit_t* asr;

    {
        auto t1 = std::chrono::high_resolution_clock::now();
        input = read_file_ok(infile);
        auto t2 = std::chrono::high_resolution_clock::now();
        time_file_read = std::chrono::duration_cast<std::chrono::milliseconds>(t2 - t1).count();
    }

    // Src -> AST
    LCompilers::LocationManager lm;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    bool ast_has_error = false;
    {
        auto t1 = std::chrono::high_resolution_clock::now();
        LCompilers::Result<LCompilers::LFortran::AST::TranslationUnit_t*>
            result = fe.get_ast2(input, lm, diagnostics);
        auto t2 = std::chrono::high_resolution_clock::now();
        time_src_to_ast = std::chrono::duration_cast<std::chrono::milliseconds>(t2 - t1).count();

        std::cerr << diagnostics.render(lm, compiler_options);
        // With --continue-compilation, the parser may recover from syntax
        // errors; continue to report semantic errors, but write no output.
        ast_has_error = diagnostics.has_error();
        if (result.ok) {
            ast = result.result;
        } else {
            LCOMPILERS_ASSERT(diagnostics.has_error())
            return 1;
        }
    }

    // AST -> ASR
    {
        diagnostics.diagnostics.clear();
        auto t1 = std::chrono::high_resolution_clock::now();
        LCompilers::Result<LCompilers::ASR::TranslationUnit_t*>
            result = fe.get_asr3(*ast, diagnostics, lm);
        auto t2 = std::chrono::high_resolution_clock::now();
        time_ast_to_asr = std::chrono::duration_cast<std::chrono::milliseconds>(t2 - t1).count();

        std::cerr << diagnostics.render(lm, compiler_options);
        if (result.ok && !ast_has_error && !diagnostics.has_error()) {
            asr = result.result;
        } else {
            LCOMPILERS_ASSERT(ast_has_error || diagnostics.has_error())
            return 2;
        }
    }

    // ASR -> x86 machine code
    {
        diagnostics.diagnostics.clear();
        auto t1 = std::chrono::high_resolution_clock::now();
        LCompilers::Result<int>
            result = LCompilers::asr_to_x86(*asr, al, outfile, time_report, diagnostics);
        auto t2 = std::chrono::high_resolution_clock::now();
        time_asr_to_x86 = std::chrono::duration_cast<std::chrono::milliseconds>(t2 - t1).count();

        std::cerr << diagnostics.render(lm, compiler_options);
        if (result.ok) {
            // pass
        } else {
            LCOMPILERS_ASSERT(diagnostics.has_error())
            return 3;
        }
    }

    if (time_report) {
        std::cout << "Allocator usage of last chunk (MB): "
            << al.size_current() / (1024. * 1024) << std::endl;
        std::cout << "Allocator chunks: " << al.num_chunks() << std::endl;
        std::cout << std::endl;
        std::cout << "Time report:" << std::endl;
        std::cout << "File reading:" << std::setw(5) << time_file_read << std::endl;
        std::cout << "Src -> AST:  " << std::setw(5) << time_src_to_ast << std::endl;
        std::cout << "AST -> ASR:  " << std::setw(5) << time_ast_to_asr << std::endl;
        std::cout << "ASR -> x86:  " << std::setw(5) << time_asr_to_x86 << std::endl;
        int64_t total = time_file_read + time_src_to_ast + time_ast_to_asr
                + time_asr_to_x86;
        std::cout << "Total:       " << std::setw(5) << total << std::endl;
    }

    return 0;
}

int compile_to_binary_wasm(const std::string &infile, const std::string &outfile,
        bool time_report,
        CompilerOptions &compiler_options)
{
    int64_t time_file_read=0;
    int64_t time_src_to_ast=0;
    int64_t time_ast_to_asr=0;
    int64_t time_asr_to_wasm=0;

    std::string input;
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::FortranEvaluator fe(compiler_options);
    Allocator al(64*1024*1024); // Allocate 64 MB
    LCompilers::LFortran::AST::TranslationUnit_t* ast;
    LCompilers::ASR::TranslationUnit_t* asr;

    {
        auto t1 = std::chrono::high_resolution_clock::now();
        input = read_file_ok(infile);
        auto t2 = std::chrono::high_resolution_clock::now();
        time_file_read = std::chrono::duration_cast<std::chrono::microseconds>(t2 - t1).count();
    }

    // Src -> AST
    LCompilers::LocationManager lm;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    bool ast_has_error = false;
    {
        auto t1 = std::chrono::high_resolution_clock::now();
        LCompilers::Result<LCompilers::LFortran::AST::TranslationUnit_t*>
            result = fe.get_ast2(input, lm, diagnostics);
        auto t2 = std::chrono::high_resolution_clock::now();
        time_src_to_ast = std::chrono::duration_cast<std::chrono::milliseconds>(t2 - t1).count();

        std::cerr << diagnostics.render(lm, compiler_options);
        // With --continue-compilation, the parser may recover from syntax
        // errors; continue to report semantic errors, but write no output.
        ast_has_error = diagnostics.has_error();
        if (result.ok) {
            ast = result.result;
        } else {
            LCOMPILERS_ASSERT(diagnostics.has_error())
            return 1;
        }
    }

    // AST -> ASR
    {
        diagnostics.diagnostics.clear();
        auto t1 = std::chrono::high_resolution_clock::now();
        LCompilers::Result<LCompilers::ASR::TranslationUnit_t*>
            result = fe.get_asr3(*ast, diagnostics, lm);
        auto t2 = std::chrono::high_resolution_clock::now();
        time_ast_to_asr = std::chrono::duration_cast<std::chrono::milliseconds>(t2 - t1).count();

        std::cerr << diagnostics.render(lm, compiler_options);
        if (result.ok && !ast_has_error && !diagnostics.has_error()) {
            asr = result.result;
        } else {
            LCOMPILERS_ASSERT(ast_has_error || diagnostics.has_error())
            return 2;
        }
    }

    // ASR -> wasm machine code
    {
        diagnostics.diagnostics.clear();
        auto t1 = std::chrono::high_resolution_clock::now();
        LCompilers::Result<int>
            result = LCompilers::asr_to_wasm(*asr, al, outfile, time_report, diagnostics, compiler_options);
        auto t2 = std::chrono::high_resolution_clock::now();
        time_asr_to_wasm = std::chrono::duration_cast<std::chrono::milliseconds>(t2 - t1).count();

        std::cerr << diagnostics.render(lm, compiler_options);
        if (result.ok) {
            // pass
        } else {
            LCOMPILERS_ASSERT(diagnostics.has_error())
            return 3;
        }
    }

    if (time_report) {
        std::cout << "Allocator usage of last chunk (MB): "
            << al.size_current() / (1024. * 1024) << std::endl;
        std::cout << "Allocator chunks: " << al.num_chunks() << std::endl;
        std::cout << std::endl;
        std::cout << "Time report:" << std::endl;
        std::cout << "File reading:" << std::setw(5) << time_file_read << std::endl;
        std::cout << "Src -> AST:  " << std::setw(5) << time_src_to_ast << std::endl;
        std::cout << "AST -> ASR:  " << std::setw(5) << time_ast_to_asr << std::endl;
        std::cout << "ASR -> wasm:  " << std::setw(5) << time_asr_to_wasm << std::endl;
        int64_t total = time_file_read + time_src_to_ast + time_ast_to_asr
                + time_asr_to_wasm;
        std::cout << "Total:       " << std::setw(5) << total << std::endl;
    }

    return 0;
}


// The C and C++ backends compile the program units of a file without a main
// program, and the modules it uses, with the main program, which therefore
// has to be compiled from source with them. A BLOCK DATA program unit is the
// exception: it gives the initial values of common blocks to the program, so
// a file of BLOCK DATA program units only is compiled to an object file of
// its own.
int check_block_data_object(const LCompilers::ASR::TranslationUnit_t &asr,
        const std::string &backend, LCompilers::diag::Diagnostics &diagnostics)
{
    for (auto &item : asr.m_symtab->get_scope()) {
        if (!LCompilers::ASR::is_a<LCompilers::ASR::BlockData_t>(*item.second)) {
            diagnostics.add(LCompilers::diag::Diagnostic(
                "the " + backend + " backend compiles a BLOCK DATA program "
                "unit in a file without a main program only if the file has "
                "no other program unit and uses no module",
                LCompilers::diag::Level::Error,
                LCompilers::diag::Stage::CodeGen, {}));
            return 1;
        }
    }
    return 0;
}

std::string get_c_compiler(const std::string &default_compiler)
{
    if (char *env_CC = std::getenv("LFORTRAN_CC")) {
        return env_CC;
    }
    if (char *env_CC = std::getenv("CC")) {
        return env_CC;
    }
    return default_compiler;
}

bool dir_has_openmp_lib(const std::filesystem::path &dir,
        LCompilers::Platform platform)
{
    std::error_code ec;
    if (!std::filesystem::is_directory(dir, ec)) {
        return false;
    }
    auto has_file = [&](const char *name) {
        std::error_code f_ec;
        return std::filesystem::exists(dir / name, f_ec);
    };
    if (platform == LCompilers::Platform::macOS_Intel
            || platform == LCompilers::Platform::macOS_ARM
            || platform == LCompilers::Platform::macOS_PowerPC) {
        return has_file("libomp.dylib") || has_file("libomp.a");
    }
    if (platform == LCompilers::Platform::Windows) {
        return has_file("libomp.lib");
    }
    return has_file("libomp.so") || has_file("libomp.a");
}

std::string resolve_openmp_lib_dir(const std::string &explicit_dir,
        const std::string &runtime_library_dir,
        LCompilers::Platform platform)
{
    if (!explicit_dir.empty()) {
        return explicit_dir;
    }
    if (const char *env_dir = std::getenv("LFORTRAN_OPENMP_LIB_DIR")) {
        if (env_dir[0] != '\0') {
            return std::string(env_dir);
        }
    }

    std::vector<std::filesystem::path> candidates;
    if (const char *omp_root = std::getenv("OpenMP_ROOT")) {
        if (omp_root[0] != '\0') {
            std::filesystem::path root(omp_root);
            candidates.push_back(root / "lib");
            candidates.push_back(root / "lib64");
        }
    }
    if (const char *conda = std::getenv("CONDA_PREFIX")) {
        if (conda[0] != '\0') {
            std::filesystem::path prefix(conda);
            if (platform == LCompilers::Platform::Windows) {
                candidates.push_back(prefix / "Library" / "lib");
            } else {
                candidates.push_back(prefix / "lib");
            }
        }
    }
    if (!runtime_library_dir.empty()) {
        std::filesystem::path rt_dir(runtime_library_dir);
        candidates.push_back(rt_dir);
        // Installed layout: <prefix>/share/lfortran/lib -> <prefix>/lib
        candidates.push_back((rt_dir / ".." / ".." / ".." / "lib").lexically_normal());
    }
    if (platform == LCompilers::Platform::macOS_Intel
            || platform == LCompilers::Platform::macOS_ARM
            || platform == LCompilers::Platform::macOS_PowerPC) {
        candidates.push_back("/opt/homebrew/opt/libomp/lib");
        candidates.push_back("/usr/local/opt/libomp/lib");
        candidates.push_back("/opt/local/lib/libomp");
    }

    for (const auto &dir : candidates) {
        if (dir_has_openmp_lib(dir, platform)) {
            return dir.string();
        }
    }
    return "";
}

// The option of a GCC-like compiler that generates code for the selected
// relocation model, with a leading space, or nothing for the default
std::string relocation_model_flag(LCompilers::RelocationModel model)
{
    switch (model) {
        case LCompilers::RelocationModel::PIC:
            return " -fPIC";
        case LCompilers::RelocationModel::PIE:
            return " -fPIE";
        case LCompilers::RelocationModel::Default:
            break;
    }
    return "";
}

bool user_provided_caffeine_lib(const std::vector<std::string> &infiles,
        const std::vector<std::string> &libraries)
{
    for (const auto &lib : libraries) {
        if (lib == "caffeine" || LCompilers::startswith(lib, "caffeine-")) {
            return true;
        }
    }
    for (const auto &infile : infiles) {
        std::string fname = std::filesystem::path(infile).filename().string();
        if (LCompilers::startswith(fname, "libcaffeine")
                && (LCompilers::endswith(fname, ".a")
                    || LCompilers::endswith(fname, ".so")
                    || LCompilers::endswith(fname, ".dylib"))) {
            return true;
        }
    }
    return false;
}

bool dir_has_caffeine_lib(const std::filesystem::path &dir)
{
    std::error_code ec;
    return !dir.empty() && std::filesystem::is_regular_file(dir / "libcaffeine-smp-seq.a", ec);
}

std::string resolve_coarray_lib_dir(const std::string &explicit_dir,
        const std::string &runtime_library_dir)
{
    std::string chosen = explicit_dir;
    if (chosen.empty()) {
        if (const char *env_dir = std::getenv("LFORTRAN_COARRAY_LIB_DIR")) {
            chosen = env_dir;
        }
    }
    if (chosen == "none") {
        return "";
    }
    if (!chosen.empty()) {
        std::filesystem::path p(chosen);
        if (dir_has_caffeine_lib(p)) {
            return p.string();
        }
        if (dir_has_caffeine_lib(p / "lib")) {
            return (p / "lib").string();
        }
        return chosen;
    }

    std::vector<std::filesystem::path> candidates;
    if (!runtime_library_dir.empty()) {
        std::filesystem::path rt_dir(runtime_library_dir);
        // Bundled conda layout: <prefix>/share/lfortran/lib -> <prefix>/share/lfortran/caffeine/lib
        candidates.push_back((rt_dir / ".." / "caffeine" / "lib").lexically_normal());
        candidates.push_back(rt_dir / "caffeine" / "lib");
        candidates.push_back(rt_dir);
    }
    for (const auto &dir : candidates) {
        if (dir_has_caffeine_lib(dir)) {
            return dir.string();
        }
    }
    return "";
}

int compile_generated_source_to_object_file(const std::string &src,
        const std::string &extension, const std::string &compiler,
        const std::string &options, const std::string &outfile,
        bool verbose) {
    std::string srcfile = temp_dir.file(
        std::filesystem::path(outfile).filename().string() + extension);
    {
        std::ofstream out;
        out.open(srcfile);
        out << src;
    }

    std::string cmd = compiler + " " + options + " -o " + quote_path(outfile)
        + " -c " + quote_path(srcfile);
    if (verbose) {
        std::cout << cmd << std::endl;
    }
    int err = system(cmd.c_str());
    if (err) {
        std::cout << "The command '" + cmd + "' failed." << std::endl;
        return 11;
    }
    return 0;
}

int compile_c_source_to_object_file(const std::string &src,
        const std::string &outfile, bool verbose,
        const std::string &rtlib_header_dir,
        const CompilerOptions &compiler_options) {
    std::string CC = get_c_compiler("gcc");
    std::string options = " -I" + rtlib_header_dir
        + relocation_model_flag(compiler_options.relocation_model);
    return compile_generated_source_to_object_file(
        src, ".c", CC, options, outfile, verbose);
}

int compile_cpp_source_to_object_file(const std::string &src,
        const std::string &outfile, bool verbose, bool kokkos,
        const std::string &rtlib_header_dir,
        const CompilerOptions &compiler_options) {
    std::string CXX = "g++";
    std::string options;
    if (compiler_options.openmp) {
        options += "-fopenmp ";
    }
    if (kokkos) {
        std::string kokkos_includedir = LCompilers::LFortran::get_kokkos_includedir();
        options += "-std=c++17 -I" + kokkos_includedir;
    }
    options += " -I" + rtlib_header_dir;
    options += relocation_model_flag(compiler_options.relocation_model);
    return compile_generated_source_to_object_file(
        src, ".cpp", CXX, options, outfile, verbose);
}

int compile_to_object_file_cpp(const std::string &infile,
        const std::string &outfile, bool verbose,
        bool assembly, bool kokkos, const std::string &rtlib_header_dir,
        CompilerOptions &compiler_options,
        bool arg_c,
        bool *found_main)
{
    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::ASR::TranslationUnit_t* asr;

    // Src -> AST -> ASR
    LCompilers::LocationManager lm;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::Result<LCompilers::ASR::TranslationUnit_t*>
        result = fe.get_asr2(input, lm, diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (result.ok && !diagnostics.has_error()) {
        asr = result.result;
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }

    // Save .mod files
    {
        int err = save_mod_files(*asr, compiler_options, lm);
        if (err) return err;
    }

    if (!LCompilers::ASRUtils::main_program_present(*asr)
            && !LCompilers::ASRUtils::block_data_present(*asr)) {
        if (!arg_c) {
            diagnostics.add(LCompilers::diag::Diagnostic(
                "no main program found; cannot build an executable. "
                "To compile this file as a library, use the `-c` option.",
                LCompilers::diag::Level::Error,
                LCompilers::diag::Stage::Semantic, {})
            );
            std::cerr << diagnostics.render(lm, compiler_options);
            return 1;
        }
        // Create an empty object file (things will be actually
        // compiled and linked when the main program is present):
        if (compiler_options.platform == LCompilers::Platform::Windows) {
            {
                std::ofstream out;
                out.open(outfile);
                out << " ";
            }
        } else {
            // An empty C translation unit, from standard input
            std::string CC = get_c_compiler("cc");
            std::string cmd = CC + " -x c -c - -o " + quote_path(outfile)
                + " < /dev/null";
            int err = system(cmd.c_str());
            if (err) {
                std::cout << "The command '" + cmd + "' failed." << std::endl;
                return 11;
            }
        }
        return 0;
    }
    if (!LCompilers::ASRUtils::main_program_present(*asr)) {
        int err = check_block_data_object(*asr, "C++", diagnostics);
        if (err) {
            std::cerr << diagnostics.render(lm, compiler_options);
            return err;
        }
    } else if (found_main) {
        *found_main = true;
    }

    // ASR -> C++
    std::string src;
    diagnostics.diagnostics.clear();
    LCompilers::Result<std::string> res
        = fe.get_cpp2(*asr, diagnostics, 1);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (res.ok) {
        src = res.result;
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 5;
    }

    // C++ -> Machine code (saves to an object file)
    if (assembly) {
        throw LCompilers::LCompilersException("Not implemented");
    } else {
        int err = compile_cpp_source_to_object_file(
            src, outfile, verbose, kokkos, rtlib_header_dir, compiler_options);
        if (err) return err;
    }

    return 0;
}

int compile_to_object_file_c(const std::string &infile,
        const std::string &outfile, bool verbose,
        bool assembly, const std::string &rtlib_header_dir,
        LCompilers::PassManager pass_manager,
        CompilerOptions &compiler_options,
        bool arg_c,
        bool *found_main)
{
    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    // Src -> AST -> ASR
    LCompilers::LocationManager lm;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::Result<LCompilers::ASR::TranslationUnit_t*>
        r = fe.get_asr2(input, lm, diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (!r.ok || diagnostics.has_error()) {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 2;
    }
    diagnostics.diagnostics.clear();
    LCompilers::ASR::TranslationUnit_t* asr = r.result;

    // Save .mod files
    {
        int err = save_mod_files(*asr, compiler_options, lm);
        if (err) return err;
    }

    if (!LCompilers::ASRUtils::main_program_present(*asr)
            && !LCompilers::ASRUtils::block_data_present(*asr)) {
        if (!arg_c) {
            diagnostics.add(LCompilers::diag::Diagnostic(
                "no main program found; cannot build an executable. "
                "To compile this file as a library, use the `-c` option.",
                LCompilers::diag::Level::Error,
                LCompilers::diag::Stage::Semantic, {})
            );
            std::cerr << diagnostics.render(lm, compiler_options);
            return 1;
        }
        // Create an empty object file (things will be actually
        // compiled and linked when the main program is present):
        if (compiler_options.platform == LCompilers::Platform::Windows) {
            {
                std::ofstream out;
                out.open(outfile);
                out << " ";
            }
        } else {
            // An empty C translation unit, from standard input
            std::string CC = get_c_compiler("cc");
            std::string cmd = CC + " -x c -c - -o " + quote_path(outfile)
                + " < /dev/null";
            int err = system(cmd.c_str());
            if (err) {
                std::cout << "The command '" + cmd + "' failed." << std::endl;
                return 11;
            }
        }
        return 0;
    }
    if (!LCompilers::ASRUtils::main_program_present(*asr)) {
        int err = check_block_data_object(*asr, "C", diagnostics);
        if (err) {
            std::cerr << diagnostics.render(lm, compiler_options);
            return err;
        }
    } else if (found_main) {
        *found_main = true;
    }

    // ASR -> C
    std::string src;
    diagnostics.diagnostics.clear();
    LCompilers::Result<std::string> res
        = fe.get_c3(*asr, diagnostics, pass_manager, 1);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (res.ok) {
        src = res.result;
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 5;
    }

    // C -> Machine code (saves to an object file)
    if (assembly) {
        throw LCompilers::LCompilersException("Not implemented");
    } else {
        int err = compile_c_source_to_object_file(
            src, outfile, verbose, rtlib_header_dir, compiler_options);
        if (err) return err;
    }

    return 0;
}

namespace {

bool is_fortran_source_file(const std::string &path) {
    return LCompilers::endswith(path, ".f90")
        || LCompilers::endswith(path, ".f")
        || LCompilers::endswith(path, ".F90")
        || LCompilers::endswith(path, ".F");
}

bool is_known_non_fortran_source_or_ir(const std::string &path) {
    return LCompilers::endswith(path, ".c")
        || LCompilers::endswith(path, ".C")
        || LCompilers::endswith(path, ".cc")
        || LCompilers::endswith(path, ".cpp")
        || LCompilers::endswith(path, ".cxx")
        || LCompilers::endswith(path, ".m")
        || LCompilers::endswith(path, ".mm")
        || LCompilers::endswith(path, ".s")
        || LCompilers::endswith(path, ".S")
        || LCompilers::endswith(path, ".ll")
        || LCompilers::endswith(path, ".bc");
}

bool is_object_or_archive_file(const std::string &path) {
    return LCompilers::endswith(path, ".o")
        || LCompilers::endswith(path, ".obj")
        || LCompilers::endswith(path, ".a")
        || LCompilers::endswith(path, ".lib")
        || LCompilers::endswith(path, ".so")
        || LCompilers::endswith(path, ".dylib");
}

bool check_fortran_source_inputs_only(
        const std::vector<std::string> &files,
        const char *option_name) {
    for (const std::string &f : files) {
        if (is_known_non_fortran_source_or_ir(f) || is_object_or_archive_file(f)) {
            std::cerr << "error: '" << option_name
                << "' does not support non-Fortran input file '" << f << "'"
                << std::endl;
            return false;
        }
    }
    return true;
}

void shift_diagnostics_locations(LCompilers::diag::Diagnostics &diags,
        uint32_t offset) {
    if (offset == 0) return;
    for (auto &d : diags.diagnostics) {
        for (auto &label : d.labels) {
            for (auto &span : label.spans) {
                if (!span.located) {
                    span.loc.first = LCompilers::LFortran::source_offset(
                        span.loc.first + offset);
                    span.loc.last = LCompilers::LFortran::source_offset(
                        span.loc.last + offset);
                }
            }
        }
    }
}

struct ProjectASTUnit {
    enum class Kind {
        Module,
        Submodule,
        Program,
        ExternalProcedure,
        BlockData,
        Other
    };
    Kind kind = Kind::Other;
    std::string name;
    std::string root_module;
    std::string parent_name;
    size_t source_index = 0;
    LCompilers::LFortran::AST::ast_t *node = nullptr;
    std::vector<std::string> used_modules;
};

// Keeps shared units (modules, submodules, external procedures, block data)
// separate from Program units so future multi-binary drivers (e.g. fpm) can
// share the parsed/sorted module graph across multiple Program targets.
struct ProjectASTUnits {
    std::vector<ProjectASTUnit> shared_units;
    std::vector<ProjectASTUnit> programs;
};

class ASTUseCollector
    : public LCompilers::LFortran::AST::BaseWalkVisitor<ASTUseCollector>
{
public:
    std::vector<std::string> used_modules;

    void visit_Use(const LCompilers::LFortran::AST::Use_t &x) {
        for (size_t i = 0; i < x.n_nature; i++) {
            if (LCompilers::LFortran::AST::is_a<
                        LCompilers::LFortran::AST::SimpleAttribute_t>(*x.m_nature[i])
                    && LCompilers::LFortran::AST::down_cast<
                        LCompilers::LFortran::AST::SimpleAttribute_t>(x.m_nature[i])->m_attr
                        == LCompilers::LFortran::AST::simple_attributeType::AttrIntrinsic) {
                return;
            }
        }
        used_modules.push_back(LCompilers::to_lower(x.m_module));
    }
};

void collect_ast_unit(LCompilers::LFortran::AST::ast_t *item,
        size_t source_index, ProjectASTUnits &project) {
    namespace AST = LCompilers::LFortran::AST;
    ProjectASTUnit unit;
    unit.source_index = source_index;
    unit.node = item;

    ASTUseCollector collector;
    collector.visit_ast(*item);
    unit.used_modules = std::move(collector.used_modules);

    if (item->type == AST::astType::mod) {
        AST::mod_t *mod = AST::down_cast<AST::mod_t>(item);
        switch (mod->type) {
            case AST::modType::Module: {
                AST::Module_t *m = AST::down_cast<AST::Module_t>(mod);
                unit.kind = ProjectASTUnit::Kind::Module;
                unit.name = LCompilers::to_lower(m->m_name);
                project.shared_units.push_back(std::move(unit));
                return;
            }
            case AST::modType::Submodule: {
                AST::Submodule_t *sm = AST::down_cast<AST::Submodule_t>(mod);
                unit.kind = ProjectASTUnit::Kind::Submodule;
                unit.name = LCompilers::to_lower(sm->m_name);
                unit.root_module = LCompilers::to_lower(sm->m_id);
                unit.parent_name = sm->m_parent_name
                    ? LCompilers::to_lower(sm->m_parent_name)
                    : unit.root_module;
                project.shared_units.push_back(std::move(unit));
                return;
            }
            case AST::modType::Program: {
                AST::Program_t *p = AST::down_cast<AST::Program_t>(mod);
                unit.kind = ProjectASTUnit::Kind::Program;
                unit.name = LCompilers::to_lower(p->m_name);
                project.programs.push_back(std::move(unit));
                return;
            }
            case AST::modType::BlockData: {
                AST::BlockData_t *bd = AST::down_cast<AST::BlockData_t>(mod);
                unit.kind = ProjectASTUnit::Kind::BlockData;
                unit.name = bd->m_name ? LCompilers::to_lower(bd->m_name) : "";
                project.shared_units.push_back(std::move(unit));
                return;
            }
        }
    } else if (item->type == AST::astType::program_unit) {
        AST::program_unit_t *pu = AST::down_cast<AST::program_unit_t>(item);
        unit.kind = ProjectASTUnit::Kind::ExternalProcedure;
        switch (pu->type) {
            case AST::program_unitType::Function:
                unit.name = LCompilers::to_lower(
                    AST::down_cast<AST::Function_t>(pu)->m_name);
                break;
            case AST::program_unitType::Subroutine:
                unit.name = LCompilers::to_lower(
                    AST::down_cast<AST::Subroutine_t>(pu)->m_name);
                break;
            case AST::program_unitType::Procedure:
                unit.name = LCompilers::to_lower(
                    AST::down_cast<AST::Procedure_t>(pu)->m_name);
                break;
        }
        project.shared_units.push_back(std::move(unit));
        return;
    }

    unit.kind = ProjectASTUnit::Kind::Other;
    project.shared_units.push_back(std::move(unit));
}

LCompilers::LFortran::AST::TranslationUnit_t *build_ordered_translation_unit(
        Allocator &al, const ProjectASTUnits &project) {
    namespace AST = LCompilers::LFortran::AST;

    std::vector<const ProjectASTUnit *> providers;
    std::vector<const ProjectASTUnit *> consumers;
    for (const ProjectASTUnit &u : project.shared_units) {
        if (u.kind == ProjectASTUnit::Kind::Module
                || u.kind == ProjectASTUnit::Kind::Submodule) {
            providers.push_back(&u);
        } else {
            consumers.push_back(&u);
        }
    }
    for (const ProjectASTUnit &p : project.programs) {
        consumers.push_back(&p);
    }

    const size_t n_prov = providers.size();
    std::unordered_map<std::string, size_t> module_to_provider;
    std::unordered_map<std::string, size_t> submod_to_provider;
    std::unordered_map<std::string, size_t> submod_bare_to_provider;
    for (size_t i = 0; i < n_prov; i++) {
        const ProjectASTUnit *u = providers[i];
        if (u->kind == ProjectASTUnit::Kind::Module) {
            module_to_provider.emplace(u->name, i);
        } else {
            submod_to_provider.emplace(u->root_module + ":" + u->name, i);
            submod_bare_to_provider.emplace(u->name, i);
        }
    }

    std::vector<std::vector<size_t>> adj(n_prov);
    std::vector<size_t> in_degree(n_prov, 0);
    std::set<std::pair<size_t, size_t>> edges;
    auto add_edge = [&](size_t dep, size_t consumer) {
        if (dep == consumer) return;
        if (edges.insert({dep, consumer}).second) {
            adj[dep].push_back(consumer);
            in_degree[consumer]++;
        }
    };

    for (size_t i = 0; i < n_prov; i++) {
        const ProjectASTUnit *u = providers[i];
        for (const std::string &used : u->used_modules) {
            auto it = module_to_provider.find(used);
            if (it != module_to_provider.end()) {
                add_edge(it->second, i);
            }
        }
        if (u->kind == ProjectASTUnit::Kind::Submodule) {
            auto root_it = module_to_provider.find(u->root_module);
            if (root_it != module_to_provider.end()) {
                add_edge(root_it->second, i);
            }
            if (u->parent_name != u->root_module) {
                auto parent_it = submod_to_provider.find(
                    u->root_module + ":" + u->parent_name);
                if (parent_it != submod_to_provider.end()) {
                    add_edge(parent_it->second, i);
                } else {
                    auto bare_it = submod_bare_to_provider.find(u->parent_name);
                    if (bare_it != submod_bare_to_provider.end()) {
                        add_edge(bare_it->second, i);
                    }
                }
            }
        }
    }

    using QueueItem = std::pair<size_t, size_t>; // (source_index, provider_idx)
    std::priority_queue<QueueItem, std::vector<QueueItem>, std::greater<QueueItem>> ready;
    for (size_t i = 0; i < n_prov; i++) {
        if (in_degree[i] == 0) {
            ready.push({providers[i]->source_index, i});
        }
    }

    std::vector<bool> emitted(n_prov, false);
    LCompilers::Vec<AST::ast_t *> ordered_items;
    ordered_items.reserve(al, n_prov + consumers.size());
    while (!ready.empty()) {
        size_t idx = ready.top().second;
        ready.pop();
        emitted[idx] = true;
        ordered_items.push_back(al, providers[idx]->node);
        for (size_t next : adj[idx]) {
            if (--in_degree[next] == 0) {
                ready.push({providers[next]->source_index, next});
            }
        }
    }
    // Preserve relative source order for any remaining cyclic provider nodes so
    // ast_to_asr reports its normal semantic diagnostic.
    for (size_t i = 0; i < n_prov; i++) {
        if (!emitted[i]) {
            ordered_items.push_back(al, providers[i]->node);
        }
    }

    std::sort(consumers.begin(), consumers.end(),
        [](const ProjectASTUnit *a, const ProjectASTUnit *b) {
            return a->source_index < b->source_index;
        });
    for (const ProjectASTUnit *u : consumers) {
        ordered_items.push_back(al, u->node);
    }

    LCompilers::Location loc;
    if (ordered_items.size() == 0) {
        loc.first = 0;
        loc.last = 0;
    } else {
        loc.first = ordered_items[0]->loc.first;
        loc.last = ordered_items[ordered_items.size() - 1]->loc.last;
    }
    return AST::down_cast2<AST::TranslationUnit_t>(AST::make_TranslationUnit_t(
        al, loc, ordered_items.p, ordered_items.size()));
}

LCompilers::Result<LCompilers::ASR::TranslationUnit_t *> assemble_monolithic_asr(
        const std::vector<std::string> &fortran_files,
        const LCompilers::CommandLineInterface::LFortranCommandLineOpts &opts,
        CompilerOptions &compiler_options,
        LCompilers::FortranEvaluator &fe,
        LCompilers::LocationManager &lm,
        LCompilers::diag::Diagnostics &diagnostics,
        int64_t *time_file_read_us = nullptr,
        int64_t *time_src_to_asr_us = nullptr) {
    Allocator &al = fe.get_al();
    ProjectASTUnits project;
    size_t unit_counter = 0;
    bool any_parse_error = false;
    int64_t total_read_us = 0;
    int64_t total_src_to_asr_us = 0;

    for (const std::string &infile : fortran_files) {
        auto t_read1 = std::chrono::high_resolution_clock::now();
        std::string input = read_file_ok(infile);
        auto t_read2 = std::chrono::high_resolution_clock::now();
        total_read_us += std::chrono::duration_cast<std::chrono::microseconds>(
            t_read2 - t_read1).count();

        auto t_parse1 = std::chrono::high_resolution_clock::now();
        CompilerOptions file_co = compiler_options;
        CompilerOptions inferred = opts.compiler_options_for_file(infile);
        file_co.fixed_form = inferred.fixed_form;
        file_co.c_preprocessor = inferred.c_preprocessor;

        uint32_t base = lm.file_ends.empty() ? 0 : lm.file_ends.back();
        LCompilers::LocationManager file_lm;
        {
            LCompilers::LocationManager::FileLocations fl;
            fl.in_filename = infile;
            file_lm.files.push_back(std::move(fl));
            file_lm.file_ends.push_back(
                LCompilers::LFortran::source_offset(input.size()));
        }

        LCompilers::diag::Diagnostics file_diag;
        const std::string *code = &input;
        std::string tmp;
        bool prescan_ok = true;

        if (file_co.c_preprocessor) {
            LCompilers::LFortran::CPreprocessor cpp(file_co);
            const std::string *cpp_input = &input;
            std::string cpp_input_with_newline;
            if (!input.empty() && input.back() != '\n') {
                cpp_input_with_newline = input;
                cpp_input_with_newline.push_back('\n');
                cpp_input = &cpp_input_with_newline;
            }
            LCompilers::Result<std::string> res = cpp.run(
                *cpp_input, file_lm, cpp.macro_definitions, file_diag);
            if (!res.ok
                    || file_diag.apply_warning_controls(
                        compiler_options.warning_controls) > 0) {
                prescan_ok = false;
            } else {
                tmp = std::move(res.result);
                code = &tmp;
            }
        }

        if (prescan_ok && (file_co.prescan || file_co.fixed_form)) {
            std::vector<std::filesystem::path> include_dirs;
            include_dirs.push_back(LCompilers::parent_path(infile));
            include_dirs.insert(include_dirs.end(),
                file_co.po.include_dirs.begin(),
                file_co.po.include_dirs.end());
            LCompilers::Result<std::string> prescan_res =
                LCompilers::LFortran::prescan(*code, file_lm,
                    file_co.fixed_form, file_co.fixed_form_line_length,
                    file_co.openmp, file_co.c_preprocessor,
                    include_dirs, file_diag);
            if (!prescan_res.ok
                    || file_diag.apply_warning_controls(
                        compiler_options.warning_controls) > 0) {
                prescan_ok = false;
            } else {
                tmp = std::move(prescan_res.result);
                code = &tmp;
            }
        }

        LCompilers::LocationManager::FileLocations fl = std::move(file_lm.files[0]);
        if (fl.out_start.empty()) {
            fl.out_start = {0, LCompilers::LFortran::source_offset(code->size())};
            fl.in_start = {0, LCompilers::LFortran::source_offset(code->size())};
            file_lm.get_newlines(input, fl.in_newlines);
        }
        for (uint32_t &p : fl.out_start) {
            p = LCompilers::LFortran::source_offset(p + base);
        }
        uint32_t file_span = std::max<uint32_t>(
            LCompilers::LFortran::source_offset(code->size()),
            file_lm.file_ends.empty() ? 0 : file_lm.file_ends[0]);
        lm.files.push_back(std::move(fl));
        lm.file_ends.push_back(
            LCompilers::LFortran::source_offset(base + file_span + 1));

        shift_diagnostics_locations(file_diag, base);
        for (auto &d : file_diag.diagnostics) {
            diagnostics.diagnostics.push_back(std::move(d));
        }

        if (!prescan_ok) {
            any_parse_error = true;
            if (!compiler_options.continue_compilation) {
                return LCompilers::Error();
            }
            continue;
        }

        LCompilers::diag::Diagnostics parse_diag;
        LCompilers::Result<LCompilers::LFortran::AST::TranslationUnit_t *>
            ast_res = LCompilers::LFortran::parse(
                al, *code, parse_diag, file_co, base);
        bool parse_promoted = parse_diag.apply_warning_controls(
            compiler_options.warning_controls) > 0;
        bool parse_failed = !ast_res.ok || parse_promoted || parse_diag.has_error();
        for (auto &d : parse_diag.diagnostics) {
            diagnostics.diagnostics.push_back(std::move(d));
        }
        auto t_parse2 = std::chrono::high_resolution_clock::now();
        total_src_to_asr_us += std::chrono::duration_cast<std::chrono::microseconds>(
            t_parse2 - t_parse1).count();

        if (parse_failed) {
            any_parse_error = true;
            if (!compiler_options.continue_compilation) {
                return LCompilers::Error();
            }
            if (!ast_res.ok) continue;
        }

        LCompilers::LFortran::AST::TranslationUnit_t *tu = ast_res.result;
        for (size_t i = 0; i < tu->n_items; i++) {
            collect_ast_unit(tu->m_items[i], unit_counter++, project);
        }
    }

    if (any_parse_error && !compiler_options.continue_compilation) {
        return LCompilers::Error();
    }

    auto t_asr1 = std::chrono::high_resolution_clock::now();
    LCompilers::LFortran::AST::TranslationUnit_t *combined_ast =
        build_ordered_translation_unit(al, project);
    LCompilers::Result<LCompilers::ASR::TranslationUnit_t *> asr_res =
        fe.get_asr3(*combined_ast, diagnostics, lm);
    auto t_asr2 = std::chrono::high_resolution_clock::now();
    total_src_to_asr_us += std::chrono::duration_cast<std::chrono::microseconds>(
        t_asr2 - t_asr1).count();

    if (time_file_read_us) *time_file_read_us = total_read_us;
    if (time_src_to_asr_us) *time_src_to_asr_us = total_src_to_asr_us;

    if (!asr_res.ok || (!compiler_options.continue_compilation && diagnostics.has_error())) {
        return LCompilers::Error();
    }
    return asr_res.result;
}

bool module_defined_in_foreign_symbols(
        const LCompilers::ASR::Module_t &m,
        const std::unordered_set<std::string> &foreign_defined_symbols) {
    if (foreign_defined_symbols.empty()) return false;
    std::string prefix = LCompilers::ASRUtils::mangle_module_prefix(
        LCompilers::to_lower(m.m_name));
    for (const std::string &sym : foreign_defined_symbols) {
        if (LCompilers::startswith(sym, prefix)) {
            return true;
        }
    }
    for (const auto &kv : m.m_symtab->get_scope()) {
        if (LCompilers::ASR::is_a<LCompilers::ASR::Function_t>(*kv.second)) {
            auto *f = LCompilers::ASR::down_cast<LCompilers::ASR::Function_t>(kv.second);
            auto *ft = LCompilers::ASRUtils::get_FunctionType(f);
            if (ft->m_abi == LCompilers::ASR::abiType::BindC
                    && ft->m_deftype == LCompilers::ASR::deftypeType::Implementation) {
                std::string cname = (ft->m_bindc_name && ft->m_bindc_name[0] != '\0')
                    ? std::string(ft->m_bindc_name)
                    : LCompilers::to_lower(f->m_name);
                if (foreign_defined_symbols.count(cname)) return true;
            }
        } else if (LCompilers::ASR::is_a<LCompilers::ASR::Variable_t>(*kv.second)) {
            auto *v = LCompilers::ASR::down_cast<LCompilers::ASR::Variable_t>(kv.second);
            if (v->m_abi == LCompilers::ASR::abiType::BindC) {
                std::string cname = (v->m_bindc_name && v->m_bindc_name[0] != '\0')
                    ? std::string(v->m_bindc_name)
                    : LCompilers::to_lower(v->m_name);
                if (foreign_defined_symbols.count(cname)) return true;
            }
        }
    }
    return false;
}

void mark_foreign_defined_modules_external(
        Allocator &al,
        LCompilers::ASR::TranslationUnit_t &tu,
        const std::unordered_set<std::string> &foreign_defined_symbols,
        const CompilerOptions &compiler_options) {
    if (foreign_defined_symbols.empty()) return;
    bool gpu_offload = compiler_options.po.gpu_offload_metal
        || compiler_options.po.gpu_offload_cuda
        || compiler_options.po.gpu_offload_hip;
    for (const auto &kv : tu.m_symtab->get_scope()) {
        if (!LCompilers::ASR::is_a<LCompilers::ASR::Module_t>(*kv.second)) continue;
        LCompilers::ASR::Module_t *m =
            LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(kv.second);
        if (!m->m_loaded_from_mod
                || LCompilers::ASRUtils::is_header_only_runtime_module(*m)
                || m->m_host_only_object) {
            continue;
        }
        if (module_defined_in_foreign_symbols(*m, foreign_defined_symbols)) {
            m->m_symtab->mark_all_variables_external(al, !gpu_offload);
            if (!gpu_offload) {
                m->m_host_only_object = true;
            }
        }
    }
}

int compile_monolithic_fortran_to_object_file(
        const std::vector<std::string> &fortran_files,
        const std::string &outfile,
        const LCompilers::CommandLineInterface::LFortranCommandLineOpts &opts,
        CompilerOptions &compiler_options,
        LCompilers::PassManager &lpm,
        Backend backend,
        const std::string &rtlib_c_header_dir,
        bool require_main_program,
        const std::unordered_set<std::string> &foreign_defined_symbols) {
    int64_t time_file_read = 0;
    int64_t time_src_to_asr = 0;
    int64_t time_save_mod = 0;
    int64_t time_opt = 0;
    int64_t time_llvm_to_bin = 0;

    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::LocationManager lm;
    LCompilers::diag::Diagnostics diagnostics;

    LCompilers::Result<LCompilers::ASR::TranslationUnit_t *> result =
        assemble_monolithic_asr(fortran_files, opts, compiler_options, fe, lm,
            diagnostics, &time_file_read, &time_src_to_asr);
    lcompilers_unique_ID_separate_compilation = "";

    std::cerr << diagnostics.render(lm, compiler_options);
    if (!result.ok || diagnostics.has_error()) {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }
    LCompilers::ASR::TranslationUnit_t *asr = result.result;

    {
        auto t1 = std::chrono::high_resolution_clock::now();
        int err = save_mod_files(*asr, compiler_options, lm);
        auto t2 = std::chrono::high_resolution_clock::now();
        time_save_mod = std::chrono::duration_cast<std::chrono::microseconds>(
            t2 - t1).count();
        if (err) return err;
    }

    mark_foreign_defined_modules_external(
        fe.get_al(), *asr, foreign_defined_symbols, compiler_options);

    bool found_main = LCompilers::ASRUtils::main_program_present(*asr);
    if (require_main_program && !found_main) {
        std::cerr << "semantic error: no main program found; "
            "cannot build an executable. To compile this file as a "
            "library, use the `-c` option." << std::endl;
        return 1;
    }

    diagnostics.diagnostics.clear();
    if (backend == Backend::llvm) {
#ifdef HAVE_LFORTRAN_LLVM
        LCompilers::ASRObjectResult pipeline_result =
            LCompilers::compile_asr_to_object(
                *asr, fortran_files[0], outfile, false, compiler_options, lpm,
                fe, lm, diagnostics);
        std::cerr << diagnostics.render(lm, compiler_options);
        if (!pipeline_result.ok) {
            return pipeline_result.status;
        }
        time_opt = pipeline_result.optimization_time_us;
        time_llvm_to_bin = pipeline_result.object_time_us;
#else
        std::cerr << "Compiling Fortran files to object files requires the LLVM backend to be enabled. Recompile with `WITH_LLVM=yes`." << std::endl;
        return 1;
#endif
    } else if (backend == Backend::c) {
        LCompilers::Result<std::string> res = fe.get_c3(*asr, diagnostics, lpm, 1);
        std::cerr << diagnostics.render(lm, compiler_options);
        if (!res.ok) {
            LCOMPILERS_ASSERT(diagnostics.has_error())
            return 5;
        }
        int err = compile_c_source_to_object_file(res.result, outfile, opts.arg_v,
            rtlib_c_header_dir, compiler_options);
        if (err) return err;
    } else if (backend == Backend::cpp) {
        LCompilers::Result<std::string> res = fe.get_cpp2(*asr, diagnostics, 1);
        std::cerr << diagnostics.render(lm, compiler_options);
        if (!res.ok) {
            LCOMPILERS_ASSERT(diagnostics.has_error())
            return 5;
        }
        int err = compile_cpp_source_to_object_file(res.result, outfile, opts.arg_v,
            true, rtlib_c_header_dir, compiler_options);
        if (err) return err;
    } else {
        throw LCompilers::LCompilersException("Backend not supported");
    }

    if (compiler_options.time_report) {
        std::string message;
        message = "Allocator usage of last chunk (MB): " +
            std::to_string(fe.get_al().size_current() / (1024. * 1024));
        compiler_options.po.vector_of_time_report.push_back(message);
        message = "Allocator chunks: " + std::to_string(fe.get_al().num_chunks());
        compiler_options.po.vector_of_time_report.push_back(message);
        message = "File reading: " + std::to_string(time_file_read / 1000) + "." + std::to_string(time_file_read % 1000) + " ms";
        compiler_options.po.vector_of_time_report.push_back(message);
        message = "Src -> ASR:  " + std::to_string(time_src_to_asr / 1000) + "." + std::to_string(time_src_to_asr % 1000) + " ms";
        compiler_options.po.vector_of_time_report.push_back(message);
        message = "ASR -> mod:  " + std::to_string(time_save_mod / 1000) + "." + std::to_string(time_save_mod % 1000) + " ms";
        compiler_options.po.vector_of_time_report.push_back(message);
        message = "LLVM opt:    " + std::to_string(time_opt / 1000) + "." + std::to_string(time_opt % 1000) + " ms";
        compiler_options.po.vector_of_time_report.push_back(message);
        message = "LLVM -> BIN: " + std::to_string(time_llvm_to_bin / 1000) + "." + std::to_string(time_llvm_to_bin % 1000) + " ms";
        compiler_options.po.vector_of_time_report.push_back(message);
    }

    return 0;
}

#ifdef HAVE_LFORTRAN_LLVM

bool is_lfortran_asr_section_name(llvm::StringRef name) {
    static const LCompilers::ASRObjectEmbedConfig cfg = lfortran_asr_embed_config();
    llvm::StringRef macho_section(cfg.macho_section_name);
    auto comma = macho_section.find(',');
    if (comma != llvm::StringRef::npos) {
        macho_section = macho_section.substr(comma + 1);
    }
    return name == cfg.elf_section_name
        || name == macho_section
        || name == cfg.coff_section_name;
}

llvm::Expected<llvm::StringRef> object_section_name(
        const llvm::object::SectionRef &section) {
#if LLVM_VERSION_MAJOR >= 10
    return section.getName();
#else
    llvm::StringRef name;
    if (auto error = section.getName(name)) {
        return llvm::errorCodeToError(error);
    }
    return name;
#endif
}

llvm::Expected<llvm::StringRef> object_section_contents(
        const llvm::object::SectionRef &section) {
#if LLVM_VERSION_MAJOR >= 9
    return section.getContents();
#else
    llvm::StringRef contents;
    if (auto error = section.getContents(contents)) {
        return llvm::errorCodeToError(error);
    }
    return contents;
#endif
}

llvm::Expected<llvm::StringRef> object_symbol_name(
        const llvm::object::SymbolRef &sym) {
    return sym.getName();
}

template <typename SymRef>
std::optional<uint32_t> object_symbol_flags(const SymRef &sym) {
    auto flags = sym.getFlags();
    if constexpr (std::is_integral_v<std::decay_t<decltype(flags)>>) {
        return static_cast<uint32_t>(flags);
    } else {
        if (!flags) {
            llvm::consumeError(flags.takeError());
            return std::nullopt;
        }
        return *flags;
    }
}

bool extract_asr_payload_from_object(
        const llvm::object::ObjectFile &object,
        std::string &payload,
        std::string &error_message) {
    for (const auto &section : object.sections()) {
        auto name_or_err = object_section_name(section);
        if (!name_or_err) {
            error_message = llvm::toString(name_or_err.takeError());
            return false;
        }
        if (!is_lfortran_asr_section_name(*name_or_err)) {
            continue;
        }
        auto contents_or_err = object_section_contents(section);
        if (!contents_or_err) {
            error_message = llvm::toString(contents_or_err.takeError());
            return false;
        }
        payload.assign(contents_or_err->data(), contents_or_err->size());
        return true;
    }
    // On WebAssembly targets, LLVM emits explicit-section globals as named
    // Wasm data segments inside the single "DATA" section rather than custom
    // sections, so inspect WasmObjectFile::dataSegments() as well.
    if (auto *wasm_obj = llvm::dyn_cast<llvm::object::WasmObjectFile>(&object)) {
        for (const llvm::object::WasmSegment &seg : wasm_obj->dataSegments()) {
            if (is_lfortran_asr_section_name(seg.Data.Name)) {
                payload.assign(
                    reinterpret_cast<const char *>(seg.Data.Content.data()),
                    seg.Data.Content.size());
                return true;
            }
        }
    }
    return false;
}

LCompilers::ASRObjectCompileOptions build_asr_object_compile_options(
        const CompilerOptions &co,
        const LCompilers::CommandLineInterface::LFortranCommandLineOpts &opts) {
    LCompilers::ASRObjectCompileOptions out;
    out.fast = co.po.fast;
    out.fast_safe = co.po.fast_safe;
    out.no_fast_math = co.po.no_fast_math;
    out.realloc_lhs_arrays = co.po.realloc_lhs_arrays;
    out.explicit_realloc_lhs = opts.explicit_realloc_lhs;
    out.stack_arrays = co.po.stack_arrays;
    out.bounds_checking = co.po.bounds_checking;
    out.explicit_bounds_checking = opts.explicit_bounds_checking;
    out.strict_bounds_checking = co.po.strict_bounds_checking;
    out.logical_short_circuit = co.po.logical_short_circuit;
    out.descriptor_index_64 = co.descriptor_index_64 || co.po.descriptor_index_64;
    out.openmp = co.openmp || co.po.openmp;
    out.coarray = co.po.coarray;
    out.verify_all_passes = co.po.verify_all_passes;
    out.dump_all_passes = co.po.dump_all_passes;
    out.dump_fortran = co.po.dump_fortran;
    out.pass_cumulative = co.po.pass_cumulative;
    out.verbose = co.po.verbose;
    out.module_name_mangling = co.po.module_name_mangling;
    out.intrinsic_module_name_mangling = co.po.intrinsic_module_name_mangling;
    out.global_symbols_mangling = co.po.global_symbols_mangling;
    out.intrinsic_symbols_mangling = co.po.intrinsic_symbols_mangling;
    out.all_symbols_mangling = co.po.all_symbols_mangling;
    out.bindc_mangling = co.po.bindc_mangling;
    out.fortran_mangling = co.po.fortran_mangling;
    out.mangle_underscore = co.po.mangle_underscore;
    out.mangle_underscore_external = co.po.mangle_underscore_external;
    out.gpu_offload_metal = co.po.gpu_offload_metal;
    out.gpu_offload_cuda = co.po.gpu_offload_cuda;
    out.gpu_offload_hip = co.po.gpu_offload_hip;
    out.gpu_cuda_warps = co.po.gpu_cuda_warps;
    out.gpu_offload_omp_loops = co.po.gpu_offload_omp_loops;
    out.gpu_allow_cpu_fallback = co.po.gpu_allow_cpu_fallback;
    out.gpu_loop_transforms = co.po.gpu_loop_transforms;
    out.gpu_cache_bytes = co.po.gpu_cache_bytes;
    out.gpu_split_min_iterations = co.po.gpu_split_min_iterations;
    out.gpu_chunk_limit = co.po.gpu_chunk_limit;
    out.internal_procedure_thunks = co.po.internal_procedure_thunks;
    out.mod_files_dir = co.po.mod_files_dir.string();
    out.include_dirs.reserve(co.po.include_dirs.size());
    for (const std::filesystem::path &p : co.po.include_dirs) {
        out.include_dirs.push_back(p.string());
    }

    out.target = co.target;
    out.march = co.march;
    out.mcpu = co.mcpu;
    out.mtune = co.mtune;
    out.code_model = co.code_model;
    out.relocation_model = co.relocation_model;
    out.emit_debug_info = co.emit_debug_info;
    out.detect_leaks = co.detect_leaks;
    out.rtlib = co.rtlib;
    out.use_runtime_colors = co.use_runtime_colors;
    out.use_stacktrace_colors = co.use_stacktrace_colors;
    out.explicit_color = opts.explicit_color;
    out.fpe_traps = co.fpe_traps;
    out.gpu_backend = co.gpu_backend;
    out.gpu_cpu_emulation = co.gpu_cpu_emulation;
    out.gpu_hip = co.gpu_hip;
    out.device_compiler = co.device_compiler;
    out.gpu_arch = co.gpu_arch;
    out.gpu_lazy_init = co.gpu_lazy_init;
    out.gpu_overlap = co.gpu_overlap;
    out.openmp_lib_dir = co.openmp_lib_dir;
    out.coarray_lib_dir = co.coarray_lib_dir;
    out.warning_controls = co.warning_controls;
    out.arg_pass = opts.arg_pass;
    out.skip_pass = opts.skip_pass;
    return out;
}

void collect_symbols_from_object(
        const llvm::object::ObjectFile &object,
        std::unordered_set<std::string> &defined_symbols,
        std::unordered_set<std::string> &undefined_symbols) {
    bool strip_leading_underscore = llvm::isa<llvm::object::MachOObjectFile>(&object);
    if (llvm::isa<llvm::object::COFFObjectFile>(&object)) {
        if (object.getArch() == llvm::Triple::x86) {
            strip_leading_underscore = true;
        }
    }

    auto process_sym = [&](const llvm::object::SymbolRef &sym) {
        std::optional<uint32_t> flags = object_symbol_flags(sym);
        if (!flags) return;
        auto name_or_err = object_symbol_name(sym);
        if (!name_or_err) {
            llvm::consumeError(name_or_err.takeError());
            return;
        }
        llvm::StringRef raw = *name_or_err;
        if (raw.empty()) return;
        if (strip_leading_underscore && raw.front() == '_') {
            raw = raw.drop_front();
        }
        if (raw.empty()) return;
        // A common block without initial values uses the definition of another file
        if (*flags & (llvm::object::SymbolRef::SF_Undefined
                | llvm::object::SymbolRef::SF_Common)) {
            undefined_symbols.insert(raw.str());
        } else if (*flags & (llvm::object::SymbolRef::SF_Global
                | llvm::object::SymbolRef::SF_Exported)) {
            defined_symbols.insert(raw.str());
        }
    };

    for (const auto &sym : object.symbols()) {
        process_sym(sym);
    }
    if (auto *elf = llvm::dyn_cast<llvm::object::ELFObjectFileBase>(&object)) {
        for (const auto &sym : elf->getDynamicSymbolIterators()) {
            process_sym(sym);
        }
    }
}

struct MonolithicASRUnit {
    std::string origin;
    std::string payload;
    LCompilers::ASRObjectManifest manifest;
};

struct MonolithicNativeArchiveMember {
    std::unordered_set<std::string> defined_symbols;
    std::unordered_set<std::string> undefined_symbols;
};

struct MonolithicLinkScanResult {
    std::vector<MonolithicASRUnit> direct_units;
    std::vector<MonolithicASRUnit> archive_units;
    // For each of `archive_units`, the number of units up to the end of its archive
    std::vector<size_t> archive_ends;
    std::vector<MonolithicNativeArchiveMember> native_archive_members;
    std::unordered_set<std::string> foreign_defined_symbols;
    std::unordered_set<std::string> foreign_undefined_symbols;
    // Symbols of native objects, archive members and shared libraries, with the
    // number of `archive_units` that precede the first definition of each
    std::unordered_map<std::string, size_t> foreign_definition_positions;
    // The first input with unknown symbols, and the number of `archive_units`
    // that precede it
    std::string unread_input;
    size_t unread_input_position = 0;
    // The number of `archive_units` that precede the last object or source file
    size_t n_units_before_last_object = 0;
    std::vector<bool> consumed_link_inputs;
    // The archives that were read. One that is given again is not read again.
    struct Archive {
        bool has_asr_members;
        bool has_native_members;
        size_t end;
    };
    std::map<std::filesystem::path, Archive> archives;
    // The `archive_ends` of archives with ASR that are given again
    std::unordered_set<size_t> repeated_archive_ends;
    bool has_foreign_native_file = false;
    bool has_foreign_native_library = false;

    void add_unread_input(const std::string &name) {
        if (!unread_input.empty()) return;
        unread_input = name;
        unread_input_position = archive_units.size();
    }
};

int inspect_archive_for_asr(
        llvm::object::Archive &archive,
        const std::string &archive_path,
        const CompilerOptions &compiler_options,
        MonolithicLinkScanResult &scan,
        bool &has_asr_members,
        bool &has_native_members) {
    std::error_code ec;
    std::filesystem::path file = std::filesystem::canonical(archive_path, ec);
    if (ec) file = archive_path;
    auto known_archive = scan.archives.find(file);
    if (known_archive != scan.archives.end()) {
        const MonolithicLinkScanResult::Archive &known = known_archive->second;
        has_asr_members = known.has_asr_members;
        has_native_members = known.has_native_members;
        if (has_asr_members) scan.repeated_archive_ends.insert(known.end);
        return 0;
    }
    has_asr_members = false;
    has_native_members = false;
    llvm::Error err = llvm::Error::success();
    for (auto child : archive.children(err)) {
        auto child_bin_or_err = child.getAsBinary();
        if (!child_bin_or_err) {
            llvm::consumeError(child_bin_or_err.takeError());
            has_native_members = true;
            scan.add_unread_input(archive_path);
            continue;
        }
        if (auto *child_obj = llvm::dyn_cast<llvm::object::ObjectFile>(
                child_bin_or_err->get())) {
            std::string payload;
            std::string sec_err;
            if (extract_asr_payload_from_object(*child_obj, payload, sec_err)) {
                if (compiler_options.separate_compilation) {
                    std::cerr << "error: archive '" << archive_path
                        << "' contains object member compiled without '--separate-compilation'; "
                        "compile all files consistently with or without '--separate-compilation'"
                        << std::endl;
                    return 1;
                }
                auto manifest_res = LCompilers::read_asr_object_manifest(payload);
                if (!manifest_res.ok) {
                    std::cerr << "error: failed to read monolithic ASR metadata from archive '"
                        << archive_path << "': " << manifest_res.error.message << std::endl;
                    return 1;
                }
                std::string member_name = archive_path;
                if (auto cname = child.getName()) {
                    member_name += "(" + cname->str() + ")";
                } else {
                    llvm::consumeError(cname.takeError());
                }
                scan.archive_units.push_back(MonolithicASRUnit{
                    std::move(member_name), std::move(payload), std::move(manifest_res.result)});
                has_asr_members = true;
            } else if (!sec_err.empty()) {
                std::cerr << "error: failed to inspect archive '" << archive_path
                    << "': " << sec_err << std::endl;
                return 1;
            } else {
                has_native_members = true;
                MonolithicNativeArchiveMember member;
                collect_symbols_from_object(*child_obj,
                    member.defined_symbols, member.undefined_symbols);
                for (const std::string &def : member.defined_symbols) {
                    scan.foreign_definition_positions.emplace(def, scan.archive_units.size());
                }
                scan.native_archive_members.push_back(std::move(member));
            }
        } else {
            has_native_members = true;
            scan.add_unread_input(archive_path);
        }
    }
    if (err) {
        std::cerr << "error: failed to read archive '" << archive_path
            << "': " << llvm::toString(std::move(err)) << std::endl;
        return 1;
    }
    scan.archive_ends.resize(scan.archive_units.size(), scan.archive_units.size());
    scan.archives[file] = {has_asr_members, has_native_members, scan.archive_units.size()};
    return 0;
}

void collect_foreign_object_symbols(const llvm::object::ObjectFile &object,
        MonolithicLinkScanResult &scan) {
    std::unordered_set<std::string> defined_symbols;
    collect_symbols_from_object(object, defined_symbols, scan.foreign_undefined_symbols);
    for (const std::string &def : defined_symbols) {
        scan.foreign_defined_symbols.insert(def);
        // A linker uses a relocatable object wherever it is on the command line
        size_t &position = scan.foreign_definition_positions.emplace(
            def, scan.archive_units.size()).first->second;
        if (object.isRelocatableObject()) position = 0;
    }
}

// Whether an argument that is passed on to the linker adds a library or an
// object file. Other files, such as a list of symbols, are not binary.
bool is_library_linker_arg(const std::string &arg) {
    if (arg == "-ld_classic" || arg == "-ld_new" || arg == "-ld64") return false;
    for (const char *prefix : {"-l", "--library=", "-weak-l", "-needed-l",
            "-reexport-l", "-hidden-l", "-upward-l"}) {
        if (LCompilers::startswith(arg, prefix)) return true;
    }
    if (arg == "--library") return true;
    std::error_code ec;
    llvm::file_magic magic;
    return std::filesystem::is_regular_file(arg, ec)
        && !llvm::identify_magic(arg, magic)
        && magic != llvm::file_magic::unknown;
}

int scan_monolithic_link_inputs(
        const LCompilers::CommandLineInterface::LFortranCommandLineOpts &opts,
        const CompilerOptions &compiler_options,
        MonolithicLinkScanResult &scan) {
    scan.consumed_link_inputs.assign(opts.link_inputs.size(), false);
    std::vector<std::string> lib_dirs;
    for (const LCompilers::LinkInput &input : opts.link_inputs) {
        if (input.kind == LCompilers::LinkInput::Kind::LibraryDir) {
            lib_dirs.push_back(input.value);
        }
    }
    const bool static_library_search = opts.static_link
        && compiler_options.platform != LCompilers::Platform::macOS_Intel
        && compiler_options.platform != LCompilers::Platform::macOS_ARM
        && compiler_options.platform != LCompilers::Platform::macOS_PowerPC;

    for (size_t idx = 0; idx < opts.link_inputs.size(); idx++) {
        const LCompilers::LinkInput &input = opts.link_inputs[idx];
        if (input.kind == LCompilers::LinkInput::Kind::File) {
            if (is_fortran_source_file(input.value)
                    || endswith(input.value, ".ll")
                    || (opts.from_asr && input.value == opts.arg_file)) {
                scan.n_units_before_last_object = scan.archive_units.size();
                continue;
            }
            auto binary_or_err = llvm::object::createBinary(input.value);
            if (!binary_or_err) {
                llvm::consumeError(binary_or_err.takeError());
                scan.has_foreign_native_file = true;
                scan.add_unread_input(input.value);
                continue;
            }
            llvm::object::Binary *bin = binary_or_err->getBinary();
            if (auto *obj = llvm::dyn_cast<llvm::object::ObjectFile>(bin)) {
                if (obj->isRelocatableObject()) {
                    scan.n_units_before_last_object = scan.archive_units.size();
                }
                std::string payload;
                std::string sec_err;
                if (extract_asr_payload_from_object(*obj, payload, sec_err)) {
                    if (compiler_options.separate_compilation) {
                        std::cerr << "error: object file '" << input.value
                            << "' was compiled without '--separate-compilation'; "
                            "compile all files consistently with or without '--separate-compilation'"
                            << std::endl;
                        return 1;
                    }
                    auto manifest_res = LCompilers::read_asr_object_manifest(payload);
                    if (!manifest_res.ok) {
                        std::cerr << "error: failed to read monolithic ASR metadata from '"
                            << input.value << "': " << manifest_res.error.message << std::endl;
                        return 1;
                    }
                    scan.direct_units.push_back(MonolithicASRUnit{
                        input.value, std::move(payload), std::move(manifest_res.result)});
                    scan.consumed_link_inputs[idx] = true;
                } else if (!sec_err.empty()) {
                    std::cerr << "error: failed to inspect object file '" << input.value
                        << "': " << sec_err << std::endl;
                    return 1;
                } else {
                    scan.has_foreign_native_file = true;
                    collect_foreign_object_symbols(*obj, scan);
                }
            } else if (auto *archive = llvm::dyn_cast<llvm::object::Archive>(bin)) {
                bool has_asr_members = false;
                bool has_native_members = false;
                int err = inspect_archive_for_asr(*archive, input.value,
                    compiler_options, scan, has_asr_members, has_native_members);
                if (err) return err;
                if (has_asr_members && !has_native_members) {
                    scan.consumed_link_inputs[idx] = true;
                } else if (has_native_members || !has_asr_members) {
                    scan.has_foreign_native_file = true;
                }
            } else {
                scan.has_foreign_native_file = true;
                scan.add_unread_input(input.value);
            }
        } else if (input.kind == LCompilers::LinkInput::Kind::Library) {
            std::filesystem::path resolved;
            bool is_static_archive = false;
            bool is_read = false;
            if (resolve_linker_library(input.value, lib_dirs,
                    compiler_options.platform, static_library_search,
                    resolved, is_static_archive)) {
                auto binary_or_err = llvm::object::createBinary(resolved.string());
                if (binary_or_err) {
                    llvm::object::Binary *bin = binary_or_err->getBinary();
                    if (is_static_archive) {
                        if (auto *archive = llvm::dyn_cast<llvm::object::Archive>(bin)) {
                            is_read = true;
                            bool has_asr_members = false;
                            bool has_native_members = false;
                            int err = inspect_archive_for_asr(*archive, resolved.string(),
                                compiler_options, scan, has_asr_members, has_native_members);
                            if (err) return err;
                            if (has_asr_members && !has_native_members) {
                                scan.consumed_link_inputs[idx] = true;
                                continue;
                            }
                        }
                    } else if (auto *obj = llvm::dyn_cast<llvm::object::ObjectFile>(bin)) {
                        is_read = true;
                        collect_foreign_object_symbols(*obj, scan);
                    }
                } else {
                    llvm::consumeError(binary_or_err.takeError());
                }
            }
            if (!is_read) scan.add_unread_input("-l" + input.value);
            scan.has_foreign_native_library = true;
        } else if (input.kind == LCompilers::LinkInput::Kind::LinkerArg
                && is_library_linker_arg(input.value)) {
            scan.add_unread_input(input.value);
        }
    }
    return 0;
}

// Returns the selected archive members that a linker extracts when it reads each
// archive once, at its first mention. Those that are needed only for a submodule
// or for native code are left out.
std::unordered_set<const MonolithicASRUnit *> members_of_first_mentions(
        const MonolithicLinkScanResult &scan,
        const std::vector<const MonolithicASRUnit *> &selected,
        const std::map<std::string, size_t> &contested) {
    std::unordered_set<const MonolithicASRUnit *> members;
    std::unordered_set<std::string> needed_globals;
    std::unordered_set<std::string> needed_modules;
    auto add_needs = [&](const MonolithicASRUnit &u) {
        needed_globals.insert(u.manifest.needed_globals.begin(), u.manifest.needed_globals.end());
        needed_modules.insert(u.manifest.needed_modules.begin(), u.manifest.needed_modules.end());
    };
    for (const MonolithicASRUnit &u : scan.direct_units) add_needs(u);
    const std::unordered_set<const MonolithicASRUnit *> is_selected(selected.begin(), selected.end());
    size_t i = scan.n_units_before_last_object;
    while (i < scan.archive_units.size()) {
        const size_t begin = i;
        bool changed = false;
        for (; i < scan.archive_ends[begin]; i++) {
            const MonolithicASRUnit &u = scan.archive_units[i];
            if (!is_selected.count(&u) || members.count(&u)) continue;
            const LCompilers::ASRObjectManifest &m = u.manifest;
            if (std::any_of(m.defined_modules.begin(), m.defined_modules.end(),
                    [&](const std::string &dm) { return needed_modules.count(dm) != 0; })
                || std::any_of(m.defined_globals.begin(), m.defined_globals.end(),
                    [&](const std::string &dg) {
                        auto first = contested.find(dg);
                        return needed_globals.count(dg) != 0
                            && (first == contested.end() || first->second == i);
                    })) {
                members.insert(&u);
                add_needs(u);
                changed = true;
            }
        }
        if (changed) i = begin;
    }
    return members;
}

// Reports a definition that the merge takes from an archive member with ASR,
// although a linker can use another one: a second body of a module procedure, or
// a native definition. The latter is safe only if it comes later, and if all
// object files come before the archive member. An input that cannot be read may
// have any definition.
//
// `contested` has the external procedures and common blocks that several archives
// define, with the index of the first definition, which is the selected one. A
// linker that reads each archive once uses it only if its member is needed by
// then, for any of its definitions. An interface that is declared and not used
// counts as needed too.
//
// Without `is_replaced`, only a repeated archive is the reason for the check.
// An input that cannot be read and bodies are not checked then.
bool has_ambiguous_archive_definition(
        const MonolithicLinkScanResult &scan,
        const std::vector<const MonolithicASRUnit *> &selected,
        const std::map<std::string, size_t> &contested, bool is_replaced) {
    auto report = [](const std::string &name) {
        std::cerr << "error: more than one definition of '" << name
            << "' in linked object files and archives" << std::endl;
        return true;
    };
    std::unordered_set<const MonolithicASRUnit *> first_members;
    if (!scan.repeated_archive_ends.empty() || !contested.empty()) {
        first_members = members_of_first_mentions(scan, selected, contested);
    }
    // Whether a linker can extract the member only at a later mention of its archive
    auto is_late = [&](const MonolithicASRUnit *u) {
        return scan.repeated_archive_ends.count(
                scan.archive_ends[static_cast<size_t>(u - scan.archive_units.data())]) != 0
            && first_members.count(u) == 0;
    };
    for (const auto &[name, definition] : contested) {
        const MonolithicASRUnit &definer = scan.archive_units[definition];
        const std::vector<std::string> &defined = definer.manifest.defined_globals;
        // A linker does not report a common block without its initial values. If it
        // skips the member that needs them, it silently uses another definition.
        const bool is_common = LCompilers::startswith(name, "common:")
                || LCompilers::startswith(name, "symbol:");
        bool is_needed_in_time = false;
        for (size_t i = 0; i < selected.size() && !is_needed_in_time; i++) {
            const MonolithicASRUnit *u = selected[i];
            if (u == &definer) continue;
            const std::vector<std::string> &needed = u->manifest.needed_globals;
            if (std::find_first_of(needed.begin(), needed.end(),
                    defined.begin(), defined.end()) == needed.end()) continue;
            if (i < scan.direct_units.size()) {
                is_needed_in_time = definition >= scan.n_units_before_last_object;
            } else {
                // Any copy of a repeated member can be the one that a linker uses
                is_needed_in_time = static_cast<size_t>(u - scan.archive_units.data())
                        < scan.archive_ends[definition]
                    && !is_late(u)
                    && (!is_common || first_members.count(u) != 0)
                    && std::count_if(selected.begin(), selected.end(),
                        [&](const MonolithicASRUnit *v) {
                            return v->payload == u->payload;
                        }) == 1;
            }
        }
        if (!is_needed_in_time) return report(name.substr(name.find_last_of(":~") + 1));
    }
    std::unordered_set<std::string> bodies;
    for (size_t i = 0; i < selected.size(); i++) {
        const LCompilers::ASRObjectManifest &m = selected[i]->manifest;
        const bool is_archive_member = i >= scan.direct_units.size();
        const size_t position = is_archive_member
            ? static_cast<size_t>(selected[i] - scan.archive_units.data()) : 0;
        auto is_ambiguous = [&](size_t foreign_position) {
            return is_archive_member && (foreign_position <= position
                || is_late(selected[i])
                || position < scan.n_units_before_last_object);
        };
        if (is_replaced && !scan.unread_input.empty()
                && is_ambiguous(scan.unread_input_position)) {
            std::cerr << "error: '" << selected[i]->origin << "' must come before '"
                << scan.unread_input << "', and after all object and source files, because '"
                << scan.unread_input << "' may have other definitions" << std::endl;
            return true;
        }
        for (const std::string &dg : m.defined_globals) {
            size_t colon = dg.find(':');
            std::string name = colon == std::string::npos ? dg : dg.substr(colon + 1);
            if (LCompilers::startswith(name, "__lcompilers_")) continue;
            if (is_replaced && LCompilers::startswith(dg, "body:")
                    && !bodies.insert(name).second) {
                return report(name);
            }
            for (const std::string &symbol : {name, name + "_"}) {
                auto it = scan.foreign_definition_positions.find(symbol);
                if (it != scan.foreign_definition_positions.end()
                        && is_ambiguous(it->second)) {
                    return report(name);
                }
            }
        }
        for (const std::string &dm : m.defined_modules) {
            const std::string prefix = LCompilers::ASRUtils::mangle_module_prefix(dm);
            for (const auto &[symbol, foreign_position] : scan.foreign_definition_positions) {
                if (LCompilers::startswith(symbol, prefix) && is_ambiguous(foreign_position)) {
                    return report(dm);
                }
            }
        }
    }
    return false;
}

// Reports two different bodies of a separate module procedure. If a member of a
// repeated archive is selected, a linker can use another one than the merge.
bool has_competing_bodies(
        const MonolithicLinkScanResult &scan,
        const std::vector<const MonolithicASRUnit *> &selected) {
    std::unordered_map<std::string, const MonolithicASRUnit *> bodies;
    for (const MonolithicASRUnit *u : selected) {
        for (const std::string &dg : u->manifest.defined_globals) {
            if (!LCompilers::startswith(dg, "body:")) continue;
            const MonolithicASRUnit *first = bodies.emplace(dg, u).first->second;
            if (first->payload == u->payload) continue;
            std::string name = dg.substr(dg.find(':') + 1);
            for (const LCompilers::ASRObjectSubmoduleEntry &sub : u->manifest.defined_submodules) {
                const std::string prefix =
                    LCompilers::ASRUtils::mangle_module_prefix(sub.root_module);
                if (LCompilers::startswith(name, prefix)) {
                    name = sub.root_module + "::" + name.substr(prefix.size());
                    break;
                }
            }
            std::cerr << "error: duplicate module procedure '" << name
                << "' in linked object files" << std::endl;
            return true;
        }
    }
    return false;
}

// Returns false after an error message.
bool select_monolithic_units(
        const MonolithicLinkScanResult &scan, bool shared_link,
        std::vector<const MonolithicASRUnit *> &selected,
        std::unordered_set<std::string> &selected_foreign_defined_symbols) {
    std::unordered_set<std::string> included_modules;
    std::unordered_set<std::string> needed_modules;
    std::unordered_set<std::string> needed_globals;
    bool has_program = false;
    selected_foreign_defined_symbols = scan.foreign_defined_symbols;

    auto add_needed_foreign_symbol = [&](const std::string &sym) {
        if (sym.empty()) return;
        needed_globals.insert(sym);
        needed_globals.insert("symbol:" + sym);
        std::string lower = LCompilers::to_lower(sym);
        needed_globals.insert(lower);
        if (lower.size() > 1 && lower.back() == '_') {
            needed_globals.insert(lower.substr(0, lower.size() - 1));
        }
    };

    auto add_unit = [&](const MonolithicASRUnit &u) {
        selected.push_back(&u);
        for (const std::string &m : u.manifest.defined_modules) {
            included_modules.insert(m);
        }
        for (const std::string &m : u.manifest.needed_modules) {
            included_modules.insert(m);
            needed_modules.insert(m);
        }
        for (const std::string &g : u.manifest.needed_globals) {
            needed_globals.insert(g);
        }
        if (!u.manifest.defined_programs.empty()) {
            has_program = true;
        }
    };

    std::vector<bool> native_selected(scan.native_archive_members.size(), false);
    auto add_native_member = [&](size_t idx) {
        native_selected[idx] = true;
        const MonolithicNativeArchiveMember &member = scan.native_archive_members[idx];
        for (const std::string &def : member.defined_symbols) {
            selected_foreign_defined_symbols.insert(def);
        }
        for (const std::string &undef : member.undefined_symbols) {
            add_needed_foreign_symbol(undef);
        }
    };

    auto native_member_is_needed = [&](const MonolithicNativeArchiveMember &member) {
        for (const std::string &def : member.defined_symbols) {
            if (needed_globals.count(def)) return true;
            std::string lower = LCompilers::to_lower(def);
            if (needed_globals.count(lower)) return true;
            if (lower.size() > 1 && lower.back() == '_'
                    && needed_globals.count(lower.substr(0, lower.size() - 1))) {
                return true;
            }
            if (!needed_modules.empty() && LCompilers::ASRUtils::is_mangled_module_symbol(lower)) {
                for (const std::string &m : needed_modules) {
                    if (LCompilers::startswith(lower,
                            LCompilers::ASRUtils::mangle_module_prefix(LCompilers::to_lower(m)))) {
                        return true;
                    }
                }
            }
        }
        return false;
    };

    std::unordered_set<std::string> object_definitions;
    for (const MonolithicASRUnit &u : scan.direct_units) {
        add_unit(u);
        object_definitions.insert(u.manifest.defined_globals.begin(),
            u.manifest.defined_globals.end());
    }
    std::unordered_map<std::string, size_t> first_definitions;
    for (size_t i = 0; i < scan.archive_units.size(); i++) {
        for (const std::string &dg : scan.archive_units[i].manifest.defined_globals) {
            if (LCompilers::startswith(dg, "external:")
                    || LCompilers::startswith(dg, "common:")
                    || LCompilers::startswith(dg, "symbol:")) {
                first_definitions.emplace(dg, i);
            }
        }
    }
    // Like a linker, do not extract a member for an external procedure, or for the
    // initial values of a common block, that an object file or an earlier archive
    // member defines. If the member is needed for something else too, the merge
    // reports the duplicate. The same member of a repeated archive is not another
    // definition.
    bool is_replaced = false;
    std::map<std::string, size_t> contested;
    auto is_defined_before = [&](size_t i, const std::string &name) {
        const std::string external = LCompilers::startswith(name, "common:")
                || LCompilers::startswith(name, "symbol:")
            ? name : "external:" + name;
        const std::vector<std::string> &defined =
            scan.archive_units[i].manifest.defined_globals;
        if (std::find(defined.begin(), defined.end(), external) == defined.end()) {
            return false;
        }
        if (object_definitions.count(external)) return true;
        const size_t first = first_definitions.at(external);
        if (first == i || scan.archive_units[first].payload == scan.archive_units[i].payload) {
            return false;
        }
        contested.emplace(name, first);
        return true;
    };
    for (const std::string &undef : scan.foreign_undefined_symbols) {
        add_needed_foreign_symbol(undef);
    }

    std::vector<bool> archive_selected(scan.archive_units.size(), false);
    if (!has_program && !shared_link && !scan.has_foreign_native_file) {
        for (size_t i = 0; i < scan.archive_units.size(); i++) {
            if (!scan.archive_units[i].manifest.defined_programs.empty()) {
                archive_selected[i] = true;
                add_unit(scan.archive_units[i]);
                break;
            }
        }
    }
    if (!has_program && !shared_link && !selected_foreign_defined_symbols.count("main")) {
        for (size_t i = 0; i < scan.native_archive_members.size(); i++) {
            if (scan.native_archive_members[i].defined_symbols.count("main")) {
                add_native_member(i);
                break;
            }
        }
    }

    bool changed = true;
    while (changed) {
        changed = false;
        for (size_t i = 0; i < scan.archive_units.size(); i++) {
            if (archive_selected[i]) continue;
            const LCompilers::ASRObjectManifest &m = scan.archive_units[i].manifest;
            bool pull = false;
            for (const std::string &dm : m.defined_modules) {
                if (needed_modules.count(dm)) {
                    pull = true;
                    break;
                }
            }
            if (!pull) {
                for (const LCompilers::ASRObjectSubmoduleEntry &sub : m.defined_submodules) {
                    if (included_modules.count(sub.root_module)
                            || included_modules.count(sub.parent_module)) {
                        pull = true;
                        break;
                    }
                }
            }
            if (!pull) {
                for (const std::string &dg : m.defined_globals) {
                    if (!needed_globals.count(dg)) continue;
                    if (is_defined_before(i, dg)) {
                        is_replaced = true;
                        continue;
                    }
                    pull = true;
                    break;
                }
            }
            if (pull) {
                archive_selected[i] = true;
                add_unit(scan.archive_units[i]);
                changed = true;
            }
        }
        for (size_t i = 0; i < scan.native_archive_members.size(); i++) {
            if (native_selected[i]) continue;
            if (native_member_is_needed(scan.native_archive_members[i])) {
                add_native_member(i);
                changed = true;
            }
        }
    }
    const bool uses_repeated_archive = std::any_of(
        selected.begin() + scan.direct_units.size(), selected.end(),
        [&](const MonolithicASRUnit *u) {
            return scan.repeated_archive_ends.count(
                scan.archive_ends[static_cast<size_t>(u - scan.archive_units.data())]) != 0;
        });
    if (uses_repeated_archive && has_competing_bodies(scan, selected)) return false;
    // These links used to stop with a duplicate definition. Accept them only if
    // no other definition is a guess.
    return !(is_replaced || uses_repeated_archive)
        || !has_ambiguous_archive_definition(scan, selected, contested, is_replaced);
}

void merge_monolithic_compile_options(
        const std::vector<const MonolithicASRUnit *> &selected_units,
        const LCompilers::CommandLineInterface::LFortranCommandLineOpts &opts,
        CompilerOptions &co,
        LCompilers::PassManager &lpm) {
    if (selected_units.empty()) return;

    // Order units so programs (main) and direct object inputs take precedence
    // for scalar options over archive library members (e.g., HOST_STATIC_LIBRARY).
    std::vector<const MonolithicASRUnit *> ordered = selected_units;
    std::stable_partition(ordered.begin(), ordered.end(),
        [](const MonolithicASRUnit *u) {
            return !u->manifest.defined_programs.empty();
        });

    bool any_fast = false;
    bool all_fast_are_safe = true;
    bool any_explicit_bounds = false;
    bool explicit_bounds_disable = false;
    bool any_explicit_realloc = false;
    bool explicit_realloc_value = false;
    bool any_explicit_color = false;
    bool explicit_stacktrace_color = true;
    const bool link_has_fast = co.po.fast || co.po.fast_safe;
    const bool link_has_gpu = !co.gpu_backend.empty();
    const bool link_has_warnings = !co.warning_controls.empty();
    const bool link_has_reloc = co.relocation_model != LCompilers::RelocationModel::Default;
    const std::string link_default_device_compiler = co.gpu_cpu_emulation
        ? "c++" : (co.gpu_hip ? "hipcc" : "nvcc");

    std::vector<std::string> merged_skip_passes;
    auto add_include_dir = [&](const std::string &dir) {
        if (dir.empty()) return;
        std::filesystem::path p(dir);
        if (std::find(co.po.include_dirs.begin(), co.po.include_dirs.end(), p)
                == co.po.include_dirs.end()) {
            co.po.include_dirs.push_back(std::move(p));
        }
    };

    for (const MonolithicASRUnit *u : ordered) {
        const LCompilers::ASRObjectCompileOptions &uo = u->manifest.compile_options;

        if (uo.fast || uo.fast_safe) {
            any_fast = true;
            if (!uo.fast_safe) {
                all_fast_are_safe = false;
            }
        }
        if (uo.no_fast_math) co.po.no_fast_math = true;
        if (uo.explicit_realloc_lhs) {
            if (!any_explicit_realloc) {
                any_explicit_realloc = true;
                explicit_realloc_value = uo.realloc_lhs_arrays;
            } else if (uo.realloc_lhs_arrays) {
                explicit_realloc_value = true;
            }
        }
        if (uo.stack_arrays) co.po.stack_arrays = true;
        if (uo.explicit_bounds_checking) {
            any_explicit_bounds = true;
            if (!uo.bounds_checking) explicit_bounds_disable = true;
        }
        if (uo.strict_bounds_checking) co.po.strict_bounds_checking = true;
        if (uo.logical_short_circuit) co.po.logical_short_circuit = true;
        if (uo.descriptor_index_64) {
            co.descriptor_index_64 = true;
            co.po.descriptor_index_64 = true;
        }
        if (uo.openmp) {
            co.openmp = true;
            co.po.openmp = true;
        }
        if (uo.coarray) co.po.coarray = true;
        if (uo.verify_all_passes) co.po.verify_all_passes = true;
        if (uo.dump_all_passes) co.po.dump_all_passes = true;
        if (uo.dump_fortran) co.po.dump_fortran = true;
        if (uo.pass_cumulative) co.po.pass_cumulative = true;
        if (uo.verbose) co.po.verbose = true;
        if (uo.module_name_mangling) co.po.module_name_mangling = true;
        if (uo.intrinsic_module_name_mangling) co.po.intrinsic_module_name_mangling = true;
        if (uo.global_symbols_mangling) co.po.global_symbols_mangling = true;
        if (uo.intrinsic_symbols_mangling) co.po.intrinsic_symbols_mangling = true;
        if (uo.all_symbols_mangling) co.po.all_symbols_mangling = true;
        if (uo.bindc_mangling) co.po.bindc_mangling = true;
        if (uo.fortran_mangling) co.po.fortran_mangling = true;
        if (uo.mangle_underscore) co.po.mangle_underscore = true;
        if (uo.mangle_underscore_external) co.po.mangle_underscore_external = true;

        if (!link_has_gpu && co.gpu_backend.empty() && !uo.gpu_backend.empty()) {
            co.gpu_backend = uo.gpu_backend;
            co.gpu_cpu_emulation = uo.gpu_cpu_emulation;
            co.gpu_hip = uo.gpu_hip;
            co.device_compiler = uo.device_compiler;
            co.po.gpu_offload_metal = uo.gpu_offload_metal;
            co.po.gpu_offload_cuda = uo.gpu_offload_cuda;
            co.po.gpu_offload_hip = uo.gpu_offload_hip;
            co.po.gpu_cuda_warps = uo.gpu_cuda_warps;
        }
        if (uo.gpu_offload_omp_loops) co.po.gpu_offload_omp_loops = true;
        if (uo.gpu_allow_cpu_fallback) co.po.gpu_allow_cpu_fallback = true;
        if (co.po.gpu_loop_transforms == "all" && uo.gpu_loop_transforms != "all"
                && !uo.gpu_loop_transforms.empty()) {
            co.po.gpu_loop_transforms = uo.gpu_loop_transforms;
        }
        if (co.po.gpu_cache_bytes == -1 && uo.gpu_cache_bytes != -1) {
            co.po.gpu_cache_bytes = uo.gpu_cache_bytes;
        }
        if (co.po.gpu_split_min_iterations == 131072
                && uo.gpu_split_min_iterations != 131072) {
            co.po.gpu_split_min_iterations = uo.gpu_split_min_iterations;
        }
        if (co.po.gpu_chunk_limit == 2147483647 && uo.gpu_chunk_limit != 2147483647) {
            co.po.gpu_chunk_limit = uo.gpu_chunk_limit;
        }
        if (co.po.internal_procedure_thunks == 8 && uo.internal_procedure_thunks != 8) {
            co.po.internal_procedure_thunks = uo.internal_procedure_thunks;
        }
        if (co.po.mod_files_dir.empty() && !uo.mod_files_dir.empty()) {
            co.po.mod_files_dir = uo.mod_files_dir;
        }
        add_include_dir(uo.mod_files_dir);
        for (const std::string &dir : uo.include_dirs) {
            add_include_dir(dir);
        }

        if (co.target.empty() && !uo.target.empty()) {
            co.target = uo.target;
        }
        if (co.march.empty() && !uo.march.empty()) co.march = uo.march;
        if (co.mcpu.empty() && !uo.mcpu.empty()) co.mcpu = uo.mcpu;
        if (co.mtune.empty() && !uo.mtune.empty()) co.mtune = uo.mtune;
        if (co.code_model == LCompilers::CodeModel::Default
                && uo.code_model != LCompilers::CodeModel::Default) {
            co.code_model = uo.code_model;
        }
        if (!link_has_reloc) {
            if (uo.relocation_model == LCompilers::RelocationModel::PIC) {
                co.relocation_model = LCompilers::RelocationModel::PIC;
            } else if (uo.relocation_model == LCompilers::RelocationModel::PIE
                    && co.relocation_model == LCompilers::RelocationModel::Default) {
                co.relocation_model = LCompilers::RelocationModel::PIE;
            }
        }
        if (uo.emit_debug_info) co.emit_debug_info = true;
        if (uo.detect_leaks) co.detect_leaks = true;
        if (uo.rtlib) co.rtlib = true;
        if (uo.use_runtime_colors) co.use_runtime_colors = true;
        if (uo.explicit_color) {
            any_explicit_color = true;
            if (!uo.use_stacktrace_colors) explicit_stacktrace_color = false;
        }
        co.fpe_traps |= uo.fpe_traps;
        if (co.gpu_arch.empty() && !uo.gpu_arch.empty()) co.gpu_arch = uo.gpu_arch;
        if (link_has_gpu && co.device_compiler == link_default_device_compiler
                && !uo.device_compiler.empty()
                && uo.device_compiler != "nvcc"
                && uo.device_compiler != "c++"
                && uo.device_compiler != "hipcc") {
            co.device_compiler = uo.device_compiler;
        }
        if (uo.gpu_lazy_init) co.gpu_lazy_init = true;
        if (uo.gpu_overlap) co.gpu_overlap = true;
        if (co.openmp_lib_dir.empty() && !uo.openmp_lib_dir.empty()) {
            co.openmp_lib_dir = uo.openmp_lib_dir;
        }
        if (co.coarray_lib_dir.empty() && !uo.coarray_lib_dir.empty()) {
            co.coarray_lib_dir = uo.coarray_lib_dir;
        }
        if (!link_has_warnings && co.warning_controls.empty()
                && !uo.warning_controls.empty()) {
            co.warning_controls = uo.warning_controls;
        }
        if (!uo.skip_pass.empty()) {
            if (std::find(merged_skip_passes.begin(), merged_skip_passes.end(),
                    uo.skip_pass) == merged_skip_passes.end()) {
                merged_skip_passes.push_back(uo.skip_pass);
            }
        }
    }

    if (!link_has_fast && any_fast) {
        co.po.fast = true;
        co.po.fast_safe = all_fast_are_safe;
    }
    if (!opts.explicit_realloc_lhs && any_explicit_realloc) {
        co.po.realloc_lhs_arrays = explicit_realloc_value;
    }
    if (!opts.explicit_bounds_checking) {
        if (any_explicit_bounds) {
            if (explicit_bounds_disable) {
                co.po.bounds_checking = false;
                co.po.strict_bounds_checking = false;
            }
        } else if (co.po.fast && !co.po.fast_safe) {
            co.po.bounds_checking = false;
            co.po.strict_bounds_checking = false;
        }
    }
    if (!opts.explicit_color && any_explicit_color) {
        co.use_stacktrace_colors = explicit_stacktrace_color;
    }
    co.po.c_long_double_kind = LCompilers::get_c_long_double_kind(co.target);
    co.po.c_pointer_kind = LCompilers::get_c_pointer_kind(co.target);

    std::string effective_arg_pass = opts.arg_pass;
    if (effective_arg_pass.empty()) {
        for (const MonolithicASRUnit *u : ordered) {
            if (!u->manifest.compile_options.arg_pass.empty()) {
                effective_arg_pass = u->manifest.compile_options.arg_pass;
                break;
            }
        }
    }
    std::string effective_skip_pass = opts.skip_pass;
    if (effective_skip_pass.empty() && !merged_skip_passes.empty()) {
        for (size_t i = 0; i < merged_skip_passes.size(); i++) {
            if (i > 0) effective_skip_pass += ",";
            effective_skip_pass += merged_skip_passes[i];
        }
    }
    if (!effective_arg_pass.empty() || !effective_skip_pass.empty()) {
        lpm.parse_pass_arg(effective_arg_pass, effective_skip_pass);
    }
}

void record_nested_symtab_remap(
        LCompilers::SymbolTable *src_st,
        LCompilers::SymbolTable *dst_st,
        std::unordered_map<LCompilers::ASR::symbol_t *, LCompilers::ASR::symbol_t *> &remap) {
    if (!src_st || !dst_st) return;
    for (const auto &kv : src_st->get_scope()) {
        LCompilers::ASR::symbol_t *ds = dst_st->get_symbol(kv.first);
        if (!ds) continue;
        remap[kv.second] = ds;
        if (LCompilers::SymbolTable *s_child = LCompilers::ASRUtils::symbol_symtab(kv.second)) {
            if (LCompilers::SymbolTable *d_child = LCompilers::ASRUtils::symbol_symtab(ds)) {
                record_nested_symtab_remap(s_child, d_child, remap);
            }
        }
    }
}

class RuntimeModuleRefRemapper
        : public LCompilers::ASR::BaseWalkVisitor<RuntimeModuleRefRemapper> {
public:
    Allocator &al;
    const std::unordered_map<std::string, std::string> &remap;

    RuntimeModuleRefRemapper(Allocator &al,
            const std::unordered_map<std::string, std::string> &remap)
        : al(al), remap(remap) {}

    void rewrite_deps(char **deps, size_t n_deps) {
        for (size_t i = 0; i < n_deps; i++) {
            if (!deps[i]) continue;
            auto it = remap.find(LCompilers::to_lower(deps[i]));
            if (it != remap.end()) {
                deps[i] = LCompilers::s2c(al, it->second);
            }
        }
    }

    void visit_ExternalSymbol(const LCompilers::ASR::ExternalSymbol_t &x) {
        if (x.m_module_name != nullptr) {
            auto it = remap.find(LCompilers::to_lower(x.m_module_name));
            if (it != remap.end()) {
                const_cast<LCompilers::ASR::ExternalSymbol_t &>(x).m_module_name =
                    LCompilers::s2c(al, it->second);
            }
        }
    }

    void visit_Program(const LCompilers::ASR::Program_t &x) {
        rewrite_deps(x.m_dependencies, x.n_dependencies);
        LCompilers::ASR::BaseWalkVisitor<RuntimeModuleRefRemapper>::visit_Program(x);
    }

    void visit_Module(const LCompilers::ASR::Module_t &x) {
        rewrite_deps(x.m_dependencies, x.n_dependencies);
        LCompilers::ASR::BaseWalkVisitor<RuntimeModuleRefRemapper>::visit_Module(x);
    }
};

void absorb_loaded_module(
        LCompilers::ASR::Module_t *src_mod,
        LCompilers::ASR::Module_t *dst_mod,
        std::unordered_map<LCompilers::ASR::symbol_t *, LCompilers::ASR::symbol_t *> &remap,
        std::vector<LCompilers::ASR::symbol_t *> &moved_syms) {
    remap[&src_mod->base] = &dst_mod->base;
    for (const auto &kv : src_mod->m_symtab->get_scope()) {
        LCompilers::ASR::symbol_t *ds = dst_mod->m_symtab->get_symbol(kv.first);
        if (ds) {
            remap[kv.second] = ds;
            if (LCompilers::SymbolTable *s_child = LCompilers::ASRUtils::symbol_symtab(kv.second)) {
                if (LCompilers::SymbolTable *d_child = LCompilers::ASRUtils::symbol_symtab(ds)) {
                    record_nested_symtab_remap(s_child, d_child, remap);
                }
            }
        } else {
            dst_mod->m_symtab->add_symbol(kv.first, kv.second);
            LCompilers::ASR::set_symbol_parent_symtab(kv.second, dst_mod->m_symtab);
            moved_syms.push_back(kv.second);
        }
    }
}

int merge_monolithic_asr_units(
        std::vector<const MonolithicASRUnit *> selected_units,
        const std::unordered_set<std::string> &foreign_defined_symbols,
        CompilerOptions &compiler_options,
        LCompilers::FortranEvaluator &fe,
        LCompilers::LocationManager &lm,
        [[maybe_unused]] LCompilers::diag::Diagnostics &diagnostics,
        LCompilers::ASR::TranslationUnit_t *&merged_tu_out,
        int64_t *time_merge_out = nullptr) {
    auto t_merge1 = std::chrono::high_resolution_clock::now();

    // Order units defining modules and submodules before consumers for clean
    // deterministic merging.
    std::stable_partition(selected_units.begin(), selected_units.end(),
        [](const MonolithicASRUnit *u) {
            return !u->manifest.defined_modules.empty()
                || !u->manifest.defined_submodules.empty();
        });

    Allocator &al = fe.get_al();
    lcompilers_unique_ID_separate_compilation = "";

    LCompilers::SymbolTable *merged_symtab = al.make_new<LCompilers::SymbolTable>(nullptr);
    LCompilers::Vec<LCompilers::ASR::asr_t *> merged_items;
    merged_items.reserve(al, 4);
    bool has_program = false;

    std::set<std::string> needed_intrinsic_modules;
    std::set<std::string> needed_user_modules;
    for (const MonolithicASRUnit *u : selected_units) {
        needed_intrinsic_modules.insert(
            u->manifest.needed_intrinsic_modules.begin(),
            u->manifest.needed_intrinsic_modules.end());
        needed_user_modules.insert(
            u->manifest.needed_modules.begin(),
            u->manifest.needed_modules.end());
    }

    // Modules like `omp_lib` and `lfortran_display` live in runtime_library_dir
    // without the `lfortran_intrinsic_` prefix; distinguish prefixed intrinsics
    // from unprefixed runtime modules.
    auto is_prefixed_intrinsic_name = [](const std::string &mod_name) {
        return LCompilers::startswith(mod_name, "lfortran_intrinsic")
            || mod_name == "iso_c_binding"
            || mod_name == "iso_fortran_env"
            || mod_name == "ieee_arithmetic"
            || mod_name == "ieee_exceptions";
    };
    auto compute_runtime_alias = [&](const std::string &mod_name) {
        if (is_prefixed_intrinsic_name(mod_name)) {
            return LCompilers::startswith(mod_name, "lfortran_intrinsic_")
                ? mod_name
                : "lfortran_intrinsic_" + mod_name;
        }
        return std::string(LCompilers::ASRUtils::runtime_module_alias_prefix) + mod_name;
    };
    auto rename_module_symbol = [&](LCompilers::ASR::Module_t *m, const std::string &new_name) {
        std::string orig_name = m->m_name ? std::string(m->m_name) : "";
        char *new_cstr = LCompilers::s2c(al, new_name);
        m->m_name = new_cstr;
        for (size_t i = 0; i < m->n_dependencies; i++) {
            if (m->m_dependencies[i] && std::string(m->m_dependencies[i]) == orig_name) {
                m->m_dependencies[i] = new_cstr;
            }
        }
    };

    struct MergedUnitRecord {
        const MonolithicASRUnit *unit;
        std::vector<LCompilers::ASR::symbol_t *> syms;
    };
    std::vector<MergedUnitRecord> merged_unit_records;
    merged_unit_records.reserve(selected_units.size());
    std::unordered_map<std::string, std::string> aliased_runtime_modules;

    auto has_custom_bindc_name = [](const LCompilers::ASR::FunctionType_t *ft) {
        return ft->m_abi == LCompilers::ASR::abiType::BindC
            && ft->m_bindc_name && ft->m_bindc_name[0] != '\0';
    };
    auto has_bindc_binding_label = [](const LCompilers::ASR::FunctionType_t *ft) {
        return ft->m_abi == LCompilers::ASR::abiType::BindC
            && (ft->m_bindc_name == nullptr || ft->m_bindc_name[0] != '\0');
    };
    auto effective_func_link_name = [&](const LCompilers::ASR::Function_t *f,
            const LCompilers::ASR::FunctionType_t *ft) {
        if (has_custom_bindc_name(ft)) {
            return std::string(ft->m_bindc_name);
        }
        std::string link_name = LCompilers::to_lower(f->m_name);
        if (compiler_options.po.mangle_underscore_external
                && !has_bindc_binding_label(ft)) {
            // The `unique_symbols` pass appends an underscore to the name of
            // an external procedure, so it differs from an equal BIND(C) label.
            link_name += "_";
        }
        return link_name;
    };
    auto has_bindc_var_definition = [](const LCompilers::ASR::Variable_t *v) {
        return v->m_abi == LCompilers::ASR::abiType::BindC
            && v->m_storage != LCompilers::ASR::storage_typeType::Parameter
            && v->m_symbolic_value != nullptr
            && (v->m_bindc_name == nullptr || v->m_bindc_name[0] != '\0');
    };
    auto effective_var_bindc_name = [](const LCompilers::ASR::Variable_t *v) {
        if (v->m_bindc_name && v->m_bindc_name[0] != '\0') {
            return std::string(v->m_bindc_name);
        }
        return LCompilers::to_lower(v->m_name);
    };

    // An interface that the compiler declared for one unit, such as
    // `~proc_f_2` for an optional dummy procedure `f`, is not an external
    // procedure: an equal name in another unit is a different interface.
    // A `f~genericprocedure` does stand for the external procedure `f`.
    auto is_generated_interface = [](const std::string &name,
            const LCompilers::ASR::FunctionType_t *ft) {
        return ft->m_deftype == LCompilers::ASR::deftypeType::Interface
            && LCompilers::LFortran::is_generated_symbol_name(name)
            && !endswith(name, LCompilers::ASRUtils::genericprocedure_suffix);
    };

    std::unordered_map<std::string, LCompilers::ASR::Function_t *> global_proc_by_link_name;
    std::unordered_map<std::string, std::string> global_proc_symtab_key;
    std::unordered_set<std::string> bindc_defined_labels;

    auto register_module_bindc_definitions = [&](LCompilers::ASR::Module_t *mod) -> bool {
        if (!mod || mod->m_loaded_from_mod || mod->m_intrinsic) {
            return true;
        }
        for (const auto &mkv : mod->m_symtab->get_scope()) {
            LCompilers::ASR::symbol_t *msym = mkv.second;
            if (LCompilers::ASR::is_a<LCompilers::ASR::Function_t>(*msym)) {
                auto *mf = LCompilers::ASR::down_cast<LCompilers::ASR::Function_t>(msym);
                auto *mft = LCompilers::ASRUtils::get_FunctionType(mf);
                if (mft->m_deftype == LCompilers::ASR::deftypeType::Implementation
                        && has_bindc_binding_label(mft)) {
                    std::string label = effective_func_link_name(mf, mft);
                    if (!bindc_defined_labels.insert(label).second) {
                        std::cerr << "error: duplicate bind(c) symbol '" << label
                            << "' in linked object files" << std::endl;
                        return false;
                    }
                }
            } else if (LCompilers::ASR::is_a<LCompilers::ASR::Variable_t>(*msym)) {
                auto *mv = LCompilers::ASR::down_cast<LCompilers::ASR::Variable_t>(msym);
                if (has_bindc_var_definition(mv)) {
                    std::string label = effective_var_bindc_name(mv);
                    if (!bindc_defined_labels.insert(label).second) {
                        std::cerr << "error: duplicate bind(c) symbol '" << label
                            << "' in linked object files" << std::endl;
                        return false;
                    }
                }
            }
        }
        return true;
    };

    auto place_global_function = [&](const std::string &name,
            LCompilers::ASR::Function_t *nf,
            const LCompilers::ASR::FunctionType_t *nft,
            std::string &placed_key) -> bool {
        LCompilers::ASR::symbol_t *occ = merged_symtab->get_symbol(name);
        if (occ == nullptr) {
            merged_symtab->add_symbol(name, &nf->base);
            LCompilers::ASR::set_symbol_parent_symtab(&nf->base, merged_symtab);
            placed_key = name;
            return true;
        }
        if (LCompilers::ASR::is_a<LCompilers::ASR::Function_t>(*occ)) {
            auto *occ_f = LCompilers::ASR::down_cast<LCompilers::ASR::Function_t>(occ);
            auto *occ_ft = LCompilers::ASRUtils::get_FunctionType(occ_f);
            std::string unique_name = merged_symtab->get_unique_name(name);
            if (has_custom_bindc_name(nft)) {
                nf->m_name = LCompilers::s2c(al, unique_name);
                merged_symtab->add_symbol(unique_name, &nf->base);
                LCompilers::ASR::set_symbol_parent_symtab(&nf->base, merged_symtab);
                placed_key = unique_name;
                return true;
            }
            if (has_custom_bindc_name(occ_ft)) {
                // `occ_f` has the custom BIND(C, NAME=...) label; relocate `occ_f`
                // under `unique_name` so `nf` (Source ABI or unnamed BIND(C))
                // keeps its Fortran link symbol name unchanged.
                std::string occ_link = effective_func_link_name(occ_f, occ_ft);
                occ_f->m_name = LCompilers::s2c(al, unique_name);
                merged_symtab->add_symbol(unique_name, occ);
                LCompilers::ASR::set_symbol_parent_symtab(occ, merged_symtab);
                if (!LCompilers::startswith(name, "__lcompilers_")) {
                    global_proc_symtab_key[occ_link] = unique_name;
                }
                merged_symtab->overwrite_symbol(name, &nf->base);
                LCompilers::ASR::set_symbol_parent_symtab(&nf->base, merged_symtab);
                placed_key = name;
                return true;
            }
            std::cerr << "error: duplicate global symbol '" << name
                << "' in linked object files" << std::endl;
            return false;
        }
        if (LCompilers::ASR::is_a<LCompilers::ASR::Module_t>(*occ)) {
            std::string unique_key = merged_symtab->get_unique_name(name);
            if (has_custom_bindc_name(nft)) {
                nf->m_name = LCompilers::s2c(al, unique_key);
            }
            merged_symtab->add_symbol(unique_key, &nf->base);
            LCompilers::ASR::set_symbol_parent_symtab(&nf->base, merged_symtab);
            placed_key = unique_key;
            return true;
        }
        std::cerr << "error: duplicate global symbol '" << name
            << "' in linked object files" << std::endl;
        return false;
    };

    std::unordered_map<LCompilers::ASR::symbol_t *, LCompilers::ASR::symbol_t *> global_remap;
    for (const MonolithicASRUnit *u : selected_units) {
        LCompilers::Result<LCompilers::ASR::TranslationUnit_t *, LCompilers::ErrorMessage>
            res = LCompilers::load_asr_object_payload(al, u->payload, *merged_symtab, lm);
        if (!res.ok) {
            std::cerr << "error: failed to load monolithic ASR from '"
                << u->origin << "': " << res.error.message << std::endl;
            return 1;
        }
        LCompilers::ASR::TranslationUnit_t *unit_tu = res.result;
        std::unordered_map<LCompilers::ASR::symbol_t *, LCompilers::ASR::symbol_t *> unit_remap;
        std::vector<LCompilers::ASR::symbol_t *> moved_syms;
        MergedUnitRecord unit_record{u, {}};
        for (const auto &kv : unit_tu->m_symtab->get_scope()) {
            const std::string &name = kv.first;
            LCompilers::ASR::symbol_t *sym = kv.second;
            if (LCompilers::ASR::is_a<LCompilers::ASR::Program_t>(*sym)) {
                if (has_program) {
                    std::cerr << "error: multiple main programs found in linked object files"
                        << std::endl;
                    return 1;
                }
                has_program = true;
            }
            if (LCompilers::ASR::is_a<LCompilers::ASR::Function_t>(*sym)) {
                auto *nf = LCompilers::ASR::down_cast<LCompilers::ASR::Function_t>(sym);
                auto *nft = LCompilers::ASRUtils::get_FunctionType(nf);
                if (LCompilers::startswith(name, "__lcompilers_")
                        || is_generated_interface(name, nft)) {
                    if (merged_symtab->get_symbol(name) == nullptr) {
                        merged_symtab->add_symbol(name, sym);
                    } else {
                        std::string unique_name = merged_symtab->get_unique_name(name);
                        nf->m_name = LCompilers::s2c(al, unique_name);
                        merged_symtab->add_symbol(unique_name, sym);
                    }
                    LCompilers::ASR::set_symbol_parent_symtab(sym, merged_symtab);
                    unit_record.syms.push_back(sym);
                    continue;
                }
                bool n_impl = nft->m_deftype
                    == LCompilers::ASR::deftypeType::Implementation;
                std::string link_name = effective_func_link_name(nf, nft);
                auto proc_it = global_proc_by_link_name.find(link_name);
                if (proc_it != global_proc_by_link_name.end()) {
                    LCompilers::ASR::Function_t *ef = proc_it->second;
                    auto *eft = LCompilers::ASRUtils::get_FunctionType(ef);
                    bool e_impl = eft->m_deftype
                        == LCompilers::ASR::deftypeType::Implementation;
                    if (e_impl && n_impl) {
                        std::cerr << "error: duplicate global procedure '" << link_name
                            << "' in linked object files" << std::endl;
                        return 1;
                    }
                    if (n_impl && !e_impl) {
                        if (has_bindc_binding_label(nft)
                                && bindc_defined_labels.count(link_name)) {
                            std::cerr << "error: duplicate bind(c) symbol '" << link_name
                                << "' in linked object files" << std::endl;
                            return 1;
                        }
                        auto key_it = global_proc_symtab_key.find(link_name);
                        if (key_it != global_proc_symtab_key.end()
                                && merged_symtab->get_symbol(key_it->second) == &ef->base) {
                            merged_symtab->erase_symbol(key_it->second);
                        }
                        std::string placed_key;
                        if (!place_global_function(name, nf, nft, placed_key)) {
                            return 1;
                        }
                        global_proc_by_link_name[link_name] = nf;
                        global_proc_symtab_key[link_name] = placed_key;
                        global_remap[&ef->base] = sym;
                        unit_record.syms.push_back(sym);
                        if (has_bindc_binding_label(nft)) {
                            bindc_defined_labels.insert(link_name);
                        }
                    } else {
                        unit_remap[sym] = &ef->base;
                    }
                    continue;
                }
                if (n_impl && has_bindc_binding_label(nft)
                        && bindc_defined_labels.count(link_name)) {
                    std::cerr << "error: duplicate bind(c) symbol '" << link_name
                        << "' in linked object files" << std::endl;
                    return 1;
                }
                std::string placed_key;
                if (!place_global_function(name, nf, nft, placed_key)) {
                    return 1;
                }
                global_proc_by_link_name[link_name] = nf;
                global_proc_symtab_key[link_name] = placed_key;
                unit_record.syms.push_back(sym);
                if (n_impl && has_bindc_binding_label(nft)) {
                    bindc_defined_labels.insert(link_name);
                }
                continue;
            }
            LCompilers::ASR::symbol_t *existing = merged_symtab->get_symbol(name);
            if (existing != nullptr) {
                if (LCompilers::ASR::is_a<LCompilers::ASR::Module_t>(*existing)
                        && LCompilers::ASR::is_a<LCompilers::ASR::Module_t>(*sym)) {
                    auto *em = LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(existing);
                    auto *nm = LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(sym);
                    if (nm->m_intrinsic != em->m_intrinsic) {
                        // Never absorb an intrinsic/runtime module into a
                        // non-intrinsic user module (or vice versa). Store the
                        // intrinsic module under a non-colliding runtime alias
                        // so both coexist cleanly in `merged_symtab`.
                        std::string alias = compute_runtime_alias(name);
                        auto place_intrinsic_at_alias = [&](LCompilers::ASR::Module_t *im,
                                std::unordered_map<LCompilers::ASR::symbol_t *, LCompilers::ASR::symbol_t *> &remap_out) -> bool {
                            LCompilers::ASR::symbol_t *at_alias = merged_symtab->get_symbol(alias);
                            if (at_alias && LCompilers::ASR::is_a<LCompilers::ASR::Module_t>(*at_alias)
                                    && LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(at_alias)->m_intrinsic) {
                                auto *am = LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(at_alias);
                                if (im->m_loaded_from_mod) {
                                    absorb_loaded_module(im, am, remap_out, moved_syms);
                                } else if (am->m_loaded_from_mod) {
                                    rename_module_symbol(im, alias);
                                    absorb_loaded_module(am, im, global_remap, moved_syms);
                                    merged_symtab->overwrite_symbol(alias, &im->base);
                                    LCompilers::ASR::set_symbol_parent_symtab(&im->base, merged_symtab);
                                } else {
                                    return false;
                                }
                                return true;
                            }
                            if (at_alias != nullptr) {
                                alias = merged_symtab->get_unique_name(alias, false);
                            }
                            rename_module_symbol(im, alias);
                            merged_symtab->add_symbol(alias, &im->base);
                            LCompilers::ASR::set_symbol_parent_symtab(&im->base, merged_symtab);
                            return true;
                        };
                        if (nm->m_intrinsic) {
                            if (!place_intrinsic_at_alias(nm, unit_remap)) {
                                std::cerr << "error: duplicate module '" << name
                                    << "' in linked object files" << std::endl;
                                return 1;
                            }
                            aliased_runtime_modules[LCompilers::to_lower(name)] = alias;
                            continue;
                        } else {
                            if (!place_intrinsic_at_alias(em, global_remap)) {
                                std::cerr << "error: duplicate module '" << name
                                    << "' in linked object files" << std::endl;
                                return 1;
                            }
                            if (!register_module_bindc_definitions(nm)) {
                                return 1;
                            }
                            merged_symtab->overwrite_symbol(name, sym);
                            LCompilers::ASR::set_symbol_parent_symtab(sym, merged_symtab);
                            unit_record.syms.push_back(sym);
                            aliased_runtime_modules[LCompilers::to_lower(name)] = alias;
                            continue;
                        }
                    }
                    if (nm->m_loaded_from_mod) {
                        absorb_loaded_module(nm, em, unit_remap, moved_syms);
                        continue;
                    }
                    if (em->m_loaded_from_mod) {
                        if (!register_module_bindc_definitions(nm)) {
                            return 1;
                        }
                        absorb_loaded_module(em, nm, global_remap, moved_syms);
                        merged_symtab->overwrite_symbol(name, sym);
                        if (!nm->m_intrinsic) {
                            unit_record.syms.push_back(sym);
                        }
                        continue;
                    }
                    std::cerr << "error: duplicate module '" << name
                        << "' in linked object files" << std::endl;
                    return 1;
                }
                if (LCompilers::ASR::is_a<LCompilers::ASR::Function_t>(*existing)
                        && LCompilers::ASR::is_a<LCompilers::ASR::Module_t>(*sym)) {
                    auto *nm = LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(sym);
                    if (!register_module_bindc_definitions(nm)) {
                        return 1;
                    }
                    auto *ef = LCompilers::ASR::down_cast<LCompilers::ASR::Function_t>(existing);
                    auto *eft = LCompilers::ASRUtils::get_FunctionType(ef);
                    std::string unique_key = merged_symtab->get_unique_name(name);
                    if (!LCompilers::startswith(name, "__lcompilers_")) {
                        std::string ef_link = effective_func_link_name(ef, eft);
                        if (has_custom_bindc_name(eft)) {
                            ef->m_name = LCompilers::s2c(al, unique_key);
                        }
                        global_proc_symtab_key[ef_link] = unique_key;
                    }
                    merged_symtab->add_symbol(unique_key, existing);
                    LCompilers::ASR::set_symbol_parent_symtab(existing, merged_symtab);
                    merged_symtab->overwrite_symbol(name, sym);
                    LCompilers::ASR::set_symbol_parent_symtab(sym, merged_symtab);
                    if (!nm->m_intrinsic) {
                        unit_record.syms.push_back(sym);
                    }
                    continue;
                }
                if (LCompilers::ASR::is_a<LCompilers::ASR::BlockData_t>(*existing)
                        && LCompilers::ASR::is_a<LCompilers::ASR::BlockData_t>(*sym)) {
                    std::cerr << "error: duplicate block data '" << name
                        << "' in linked object files" << std::endl;
                    return 1;
                }
                if (LCompilers::ASR::is_a<LCompilers::ASR::ExternalSymbol_t>(*existing)
                        && LCompilers::ASR::is_a<LCompilers::ASR::ExternalSymbol_t>(*sym)) {
                    std::string unique_key = merged_symtab->get_unique_name(name);
                    LCompilers::ASR::down_cast<LCompilers::ASR::ExternalSymbol_t>(sym)->m_name =
                        LCompilers::s2c(al, unique_key);
                    merged_symtab->add_symbol(unique_key, sym);
                    LCompilers::ASR::set_symbol_parent_symtab(sym, merged_symtab);
                    unit_record.syms.push_back(sym);
                    continue;
                }
                std::cerr << "error: duplicate global symbol '" << name
                    << "' in linked object files" << std::endl;
                return 1;
            }
            if (LCompilers::ASR::is_a<LCompilers::ASR::Module_t>(*sym)) {
                auto *nm = LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(sym);
                if (!register_module_bindc_definitions(nm)) {
                    return 1;
                }
            } else if (LCompilers::ASR::is_a<LCompilers::ASR::Variable_t>(*sym)) {
                auto *nv = LCompilers::ASR::down_cast<LCompilers::ASR::Variable_t>(sym);
                if (has_bindc_var_definition(nv)) {
                    std::string label = effective_var_bindc_name(nv);
                    if (!bindc_defined_labels.insert(label).second) {
                        std::cerr << "error: duplicate bind(c) symbol '" << label
                            << "' in linked object files" << std::endl;
                        return 1;
                    }
                }
            }
            merged_symtab->add_symbol(name, sym);
            LCompilers::ASR::set_symbol_parent_symtab(sym, merged_symtab);
            if (!LCompilers::ASR::is_a<LCompilers::ASR::Module_t>(*sym)
                    || !LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(sym)->m_intrinsic) {
                unit_record.syms.push_back(sym);
            }
        }
        if (!unit_remap.empty()) {
            LCompilers::remap_symbol_pointers(*unit_tu, unit_remap);
            for (LCompilers::ASR::symbol_t *ms : moved_syms) {
                LCompilers::remap_symbol_pointers(*ms, unit_remap);
            }
        }
        for (LCompilers::ASR::symbol_t *ms : moved_syms) {
            unit_record.syms.push_back(ms);
        }
        merged_unit_records.push_back(std::move(unit_record));
        for (size_t i = 0; i < unit_tu->n_items; i++) {
            merged_items.push_back(al, unit_tu->m_items[i]);
        }
    }

    LCompilers::Location loc;
    LCompilers::ASR::TranslationUnit_t *merged_tu =
        LCompilers::ASR::down_cast2<LCompilers::ASR::TranslationUnit_t>(
            LCompilers::ASR::make_TranslationUnit_t(al, loc, merged_symtab,
                merged_items.p, merged_items.size(), nullptr));
    if (!global_remap.empty()) {
        LCompilers::remap_symbol_pointers(*merged_tu, global_remap);
    }
    LCompilers::ASR::fix_symbol_table_parents(*merged_tu);

    auto find_module_in_symtab = [&](const std::string &mod_name,
            bool require_intrinsic) -> LCompilers::ASR::Module_t * {
        auto get_matching = [&](const std::string &key, bool alias) -> LCompilers::ASR::Module_t * {
            LCompilers::ASR::symbol_t *s = merged_symtab->get_symbol(key);
            if (!s || !LCompilers::ASR::is_a<LCompilers::ASR::Module_t>(*s)) return nullptr;
            auto *m = LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(s);
            if (require_intrinsic || alias) {
                return m->m_intrinsic ? m : nullptr;
            }
            return m;
        };
        if (auto *m = get_matching(mod_name, false)) return m;
        if (require_intrinsic) {
            auto ait = aliased_runtime_modules.find(LCompilers::to_lower(mod_name));
            if (ait != aliased_runtime_modules.end()) {
                if (auto *m = get_matching(ait->second, true)) return m;
            }
        }
        if (LCompilers::startswith(mod_name, "lfortran_intrinsic_iso")) {
            if (auto *m = get_matching(mod_name.substr(19), true)) return m;
        }
        if (!LCompilers::startswith(mod_name, "lfortran_intrinsic_")) {
            if (auto *m = get_matching("lfortran_intrinsic_" + mod_name, true)) return m;
        }
        if (LCompilers::startswith(mod_name, LCompilers::ASRUtils::runtime_module_alias_prefix)) {
            std::string short_name = mod_name.substr(
                std::strlen(LCompilers::ASRUtils::runtime_module_alias_prefix));
            if (auto *m = get_matching(short_name, true)) return m;
        } else {
            if (auto *m = get_matching(
                    std::string(LCompilers::ASRUtils::runtime_module_alias_prefix) + mod_name,
                    true)) {
                return m;
            }
        }
        return nullptr;
    };
    auto has_module_in_symtab = [&](const std::string &mod_name, bool require_intrinsic) -> bool {
        return find_module_in_symtab(mod_name, require_intrinsic) != nullptr;
    };

    std::set<std::string> loaded_submodules;
    bool load_failed = false;
    std::string load_error_msg;
    auto err_fn = [&](const std::string &msg, const LCompilers::Location &) {
        load_failed = true;
        load_error_msg = msg;
    };

    // Load `iso_*` intrinsic modules before `ieee_*` so that when a program
    // also defines a non-intrinsic user module named `iso_fortran_env`, the
    // intrinsic `lfortran_intrinsic_iso_fortran_env` is already present when
    // `lfortran_intrinsic_ieee_arithmetic` resolves its dependencies.
    std::vector<std::string> ordered_intrinsics(
        needed_intrinsic_modules.begin(), needed_intrinsic_modules.end());
    std::stable_partition(ordered_intrinsics.begin(), ordered_intrinsics.end(),
        [](const std::string &m) {
            return m.find("iso_") != std::string::npos;
        });
    for (const std::string &mod_name : ordered_intrinsics) {
        LCompilers::ASR::Module_t *loaded_mod = find_module_in_symtab(mod_name, true);
        if (!loaded_mod) {
            bool use_intrinsic_prefix = is_prefixed_intrinsic_name(mod_name);
            loaded_mod = LCompilers::ASRUtils::load_module(al, merged_symtab, mod_name, loc,
                use_intrinsic_prefix, loaded_submodules, compiler_options.po,
                false, err_fn, lm, false, false, true);
            if (load_failed) {
                std::cerr << "error: " << load_error_msg << std::endl;
                return 1;
            }
        }
        if (loaded_mod && loaded_mod->m_name != nullptr) {
            std::string actual_name(loaded_mod->m_name);
            if (LCompilers::to_lower(actual_name) != LCompilers::to_lower(mod_name)) {
                aliased_runtime_modules[LCompilers::to_lower(mod_name)] = actual_name;
            }
        }
    }

    // Load any remaining user/runtime modules not provided by linked `.lfortran_asr`
    // objects (e.g., separately compiled modules, shared-library modules,
    // parameter-only modules, or transitive intrinsic modules).
    std::unordered_set<std::string> attempted_module_loads;
    bool loaded_any = true;
    while (loaded_any) {
        loaded_any = false;
        std::vector<std::string> candidates(
            needed_user_modules.begin(), needed_user_modules.end());
        std::vector<std::string> mod_deps =
            LCompilers::ASRUtils::determine_module_dependencies(*merged_tu);
        candidates.insert(candidates.end(), mod_deps.begin(), mod_deps.end());
        for (const auto &kv : merged_symtab->get_scope()) {
            if (LCompilers::ASR::is_a<LCompilers::ASR::Module_t>(*kv.second)) {
                auto *m = LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(kv.second);
                if (m->m_parent_module != nullptr) {
                    candidates.push_back(std::string(m->m_parent_module));
                }
            } else if (LCompilers::ASR::is_a<LCompilers::ASR::Program_t>(*kv.second)) {
                auto *p = LCompilers::ASR::down_cast<LCompilers::ASR::Program_t>(kv.second);
                for (size_t i = 0; i < p->n_dependencies; i++) {
                    candidates.push_back(std::string(p->m_dependencies[i]));
                }
            }
        }
        for (const std::string &mod_name : candidates) {
            if (merged_symtab->get_symbol(mod_name) != nullptr) continue;
            bool is_intrinsic = LCompilers::startswith(mod_name, "lfortran_intrinsic");
            if (has_module_in_symtab(mod_name, is_intrinsic)) continue;
            if (!attempted_module_loads.insert(mod_name).second) continue;
            bool foreign_by_prefix = false;
            if (!is_intrinsic && !foreign_defined_symbols.empty()) {
                std::string prefix = LCompilers::ASRUtils::mangle_module_prefix(
                    LCompilers::to_lower(mod_name));
                for (const std::string &sym : foreign_defined_symbols) {
                    if (LCompilers::startswith(sym, prefix)) {
                        foreign_by_prefix = true;
                        break;
                    }
                }
            }
            size_t before_count = merged_symtab->get_scope().size();
            LCompilers::ASRUtils::load_module(al, merged_symtab, mod_name, loc,
                is_intrinsic, loaded_submodules, compiler_options.po, false,
                err_fn, lm, false, !foreign_by_prefix);
            if (load_failed) {
                std::cerr << "error: " << load_error_msg << std::endl;
                return 1;
            }
            if (merged_symtab->get_scope().size() > before_count) {
                loaded_any = true;
            }
        }
    }

    mark_foreign_defined_modules_external(
        al, *merged_tu, foreign_defined_symbols, compiler_options);
    if (!aliased_runtime_modules.empty()) {
        for (const MergedUnitRecord &rec : merged_unit_records) {
            std::unordered_map<std::string, std::string> unit_alias_map;
            for (const std::string &needed : rec.unit->manifest.needed_intrinsic_modules) {
                std::string key = LCompilers::to_lower(needed);
                auto it = aliased_runtime_modules.find(key);
                if (it != aliased_runtime_modules.end()) {
                    unit_alias_map.emplace(key, it->second);
                }
            }
            if (unit_alias_map.empty()) continue;
            RuntimeModuleRefRemapper remapper(al, unit_alias_map);
            for (LCompilers::ASR::symbol_t *s : rec.syms) {
                remapper.visit_symbol(*s);
            }
        }
    }
    LCompilers::ASR::fix_symbol_table_parents(*merged_tu);
    try {
        LCompilers::fix_external_symbols(*merged_tu, *merged_symtab);
    } catch (const LCompilers::LCompilersException &e) {
        std::string reason = e.msg();
        const std::string ext_prefix = "ExternalSymbol cannot be resolved, ";
        if (LCompilers::startswith(reason, ext_prefix)) {
            reason = reason.substr(ext_prefix.size());
        }
        std::cerr << "error: failed to resolve external symbols while linking monolithic objects: "
            << reason << std::endl;
        return 1;
    }
    {
        LCompilers::PassUtils::UpdateDependenciesVisitor dep_visitor(al);
        dep_visitor.visit_TranslationUnit(*merged_tu);
    }

#if defined(WITH_LFORTRAN_ASSERT)
    if (!LCompilers::asr_verify(*merged_tu, true, diagnostics)) {
        std::cerr << diagnostics.render(lm, compiler_options);
        throw LCompilers::LCompilersException("Verify failed on merged monolithic ASR");
    }
#endif

    auto t_merge2 = std::chrono::high_resolution_clock::now();
    if (time_merge_out) {
        *time_merge_out = std::chrono::duration_cast<std::chrono::microseconds>(
            t_merge2 - t_merge1).count();
    }
    merged_tu_out = merged_tu;
    return 0;
}

int compile_merged_asr_units_to_object_file(
        std::vector<const MonolithicASRUnit *> selected_units,
        const std::unordered_set<std::string> &foreign_defined_symbols,
        const std::string &outfile,
        CompilerOptions &compiler_options,
        LCompilers::PassManager &lpm,
        bool require_main_program) {
    int64_t time_merge = 0;
    int64_t time_opt = 0;
    int64_t time_llvm_to_bin = 0;

    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::LocationManager lm;
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::ASR::TranslationUnit_t *merged_tu = nullptr;
    int merge_err = merge_monolithic_asr_units(selected_units,
        foreign_defined_symbols, compiler_options, fe, lm, diagnostics,
        merged_tu, &time_merge);
    if (merge_err) return merge_err;

    if (require_main_program && !LCompilers::ASRUtils::main_program_present(*merged_tu)) {
        std::cerr << "semantic error: no main program found; "
            "cannot build an executable. To compile this file as a "
            "library, use the `-c` option." << std::endl;
        return 1;
    }

    diagnostics.diagnostics.clear();
    std::string primary_origin = selected_units.empty() ? outfile : selected_units[0]->origin;
    LCompilers::ASRObjectResult pipeline_result =
        LCompilers::compile_asr_to_object(
            *merged_tu, primary_origin, outfile, false, compiler_options, lpm,
            fe, lm, diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (!pipeline_result.ok) {
        return pipeline_result.status;
    }
    time_opt = pipeline_result.optimization_time_us;
    time_llvm_to_bin = pipeline_result.object_time_us;

    if (compiler_options.time_report) {
        std::string message;
        message = "Allocator usage of last chunk (MB): " +
            std::to_string(fe.get_al().size_current() / (1024. * 1024));
        compiler_options.po.vector_of_time_report.push_back(message);
        message = "Allocator chunks: " + std::to_string(fe.get_al().num_chunks());
        compiler_options.po.vector_of_time_report.push_back(message);
        message = "Src -> ASR:  " + std::to_string(time_merge / 1000) + "." + std::to_string(time_merge % 1000) + " ms";
        compiler_options.po.vector_of_time_report.push_back(message);
        message = "LLVM opt:    " + std::to_string(time_opt / 1000) + "." + std::to_string(time_opt % 1000) + " ms";
        compiler_options.po.vector_of_time_report.push_back(message);
        message = "LLVM -> BIN: " + std::to_string(time_llvm_to_bin / 1000) + "." + std::to_string(time_llvm_to_bin % 1000) + " ms";
        compiler_options.po.vector_of_time_report.push_back(message);
    }
    return 0;
}
#endif // HAVE_LFORTRAN_LLVM

bool should_use_monolithic_show(
        const LCompilers::CommandLineInterface::LFortranCommandLineOpts &opts,
        const CompilerOptions &compiler_options) {
    if (compiler_options.separate_compilation || opts.from_asr) {
        return false;
    }
    return opts.arg_files.size() > 1
        || is_object_or_archive_file(opts.arg_file)
        || is_known_non_fortran_source_or_ir(opts.arg_file);
}

struct MonolithicShowASR {
    LCompilers::ASR::TranslationUnit_t *asr = nullptr;
    std::string primary_file;
    bool has_error_w_cc = false;
    int exit_code = 0;
};

MonolithicShowASR load_monolithic_asr_for_show(
        const LCompilers::CommandLineInterface::LFortranCommandLineOpts &opts,
        CompilerOptions &compiler_options,
        [[maybe_unused]] LCompilers::PassManager &lpm,
        LCompilers::FortranEvaluator &fe,
        LCompilers::LocationManager &lm,
        LCompilers::diag::Diagnostics &diagnostics,
        const char *option_name,
        int parse_err_code = 1,
        bool allow_foreign_inputs = false) {
    MonolithicShowASR out;
    std::vector<std::string> fortran_files;
    std::string first_foreign_err;
    bool has_foreign_inputs = false;
#ifdef HAVE_LFORTRAN_LLVM
    MonolithicLinkScanResult scan;
    bool has_asr_objects = false;
#endif

    auto reject_or_skip = [&](const std::string &msg) -> bool {
        if (!allow_foreign_inputs) {
            std::cerr << msg << std::endl;
            out.exit_code = 1;
            return false;
        }
        has_foreign_inputs = true;
        if (first_foreign_err.empty()) {
            first_foreign_err = msg;
        }
        return true;
    };

    for (const std::string &f : opts.arg_files) {
        if (is_known_non_fortran_source_or_ir(f)) {
            if (!reject_or_skip(std::string("error: '") + option_name
                    + "' does not support non-Fortran input file '" + f + "'")) {
                return out;
            }
#ifdef HAVE_LFORTRAN_LLVM
            scan.has_foreign_native_file = true;
#endif
            continue;
        }
        if (is_object_or_archive_file(f)) {
#ifdef HAVE_LFORTRAN_LLVM
            auto binary_or_err = llvm::object::createBinary(f);
            if (!binary_or_err) {
                llvm::consumeError(binary_or_err.takeError());
                if (!reject_or_skip(std::string("error: '") + option_name
                        + "' does not support non-Fortran input file '" + f + "'")) {
                    return out;
                }
                scan.has_foreign_native_file = true;
                continue;
            }
            llvm::object::Binary *bin = binary_or_err->getBinary();
            if (auto *obj = llvm::dyn_cast<llvm::object::ObjectFile>(bin)) {
                std::string payload;
                std::string sec_err;
                if (extract_asr_payload_from_object(*obj, payload, sec_err)) {
                    auto manifest_res = LCompilers::read_asr_object_manifest(payload);
                    if (!manifest_res.ok) {
                        std::cerr << "error: failed to read monolithic ASR metadata from '"
                            << f << "': " << manifest_res.error.message << std::endl;
                        out.exit_code = 1;
                        return out;
                    }
                    scan.direct_units.push_back(MonolithicASRUnit{
                        f, std::move(payload), std::move(manifest_res.result)});
                    has_asr_objects = true;
                } else if (!sec_err.empty()) {
                    std::cerr << "error: failed to inspect object file '" << f
                        << "': " << sec_err << std::endl;
                    out.exit_code = 1;
                    return out;
                } else {
                    if (!reject_or_skip(std::string("error: '") + option_name
                            + "' does not support native object file '" + f
                            + "' without monolithic ASR")) {
                        return out;
                    }
                    scan.has_foreign_native_file = true;
                    collect_foreign_object_symbols(*obj, scan);
                }
            } else if (auto *archive = llvm::dyn_cast<llvm::object::Archive>(bin)) {
                bool has_asr_members = false;
                bool has_native_members = false;
                int err = inspect_archive_for_asr(*archive, f, compiler_options,
                    scan, has_asr_members, has_native_members);
                if (err) {
                    out.exit_code = err;
                    return out;
                }
                if (!has_asr_members) {
                    if (!reject_or_skip(std::string("error: '") + option_name
                            + "' does not support native archive '" + f
                            + "' without monolithic ASR")) {
                        return out;
                    }
                    scan.has_foreign_native_file = true;
                } else if (has_native_members && !allow_foreign_inputs) {
                    std::cerr << "error: '" << option_name
                        << "' does not support archive '" << f
                        << "' containing native objects without monolithic ASR"
                        << std::endl;
                    out.exit_code = 1;
                    return out;
                } else {
                    if (has_native_members) {
                        has_foreign_inputs = true;
                        scan.has_foreign_native_file = true;
                    }
                    has_asr_objects = true;
                }
            } else {
                if (!reject_or_skip(std::string("error: '") + option_name
                        + "' does not support non-Fortran input file '" + f + "'")) {
                    return out;
                }
                scan.has_foreign_native_file = true;
            }
#else
            if (!reject_or_skip(std::string("error: '") + option_name
                    + "' does not support non-Fortran input file '" + f + "'")) {
                return out;
            }
#endif
        } else {
            fortran_files.push_back(f);
        }
    }

    if (fortran_files.empty()
#ifdef HAVE_LFORTRAN_LLVM
            && !has_asr_objects
#endif
    ) {
        std::cerr << (first_foreign_err.empty()
            ? std::string("error: '") + option_name
                + "' requires at least one Fortran input file"
            : first_foreign_err) << std::endl;
        out.exit_code = 1;
        return out;
    }

    if (allow_foreign_inputs && has_foreign_inputs) {
        compiler_options.po.export_public_symbols = true;
        compiler_options.po.skip_removal_of_unused_procedures_in_pass_array_by_data = true;
    }

#ifdef HAVE_LFORTRAN_LLVM
    if (has_asr_objects) {
        if (!fortran_files.empty()) {
            LCompilers::FortranEvaluator src_fe(compiler_options);
            LCompilers::LocationManager src_lm;
            LCompilers::diag::Diagnostics src_diag;
            auto src_res = assemble_monolithic_asr(
                fortran_files, opts, compiler_options, src_fe, src_lm, src_diag);
            std::cerr << src_diag.render(src_lm, compiler_options);
            if (!src_res.ok || src_diag.has_error()) {
                LCOMPILERS_ASSERT(src_diag.has_error())
                out.exit_code = parse_err_code;
                return out;
            }
            LCompilers::ASRObjectCompileOptions src_compile_opts =
                build_asr_object_compile_options(compiler_options, opts);
            std::string src_payload = LCompilers::save_asr_object_payload(
                *src_res.result, src_lm, fortran_files.size(), src_compile_opts);
            auto manifest_res = LCompilers::read_asr_object_manifest(src_payload);
            if (!manifest_res.ok) {
                std::cerr << "error: failed to build monolithic ASR metadata: "
                    << manifest_res.error.message << std::endl;
                out.exit_code = 1;
                return out;
            }
            scan.direct_units.push_back(MonolithicASRUnit{
                fortran_files[0], std::move(src_payload), std::move(manifest_res.result)});
        }

        std::unordered_set<std::string> selected_foreign_defined_symbols;
        std::vector<const MonolithicASRUnit *> selected_units;
        if (scan.direct_units.empty() && !scan.archive_units.empty()) {
            for (const MonolithicASRUnit &u : scan.archive_units) {
                selected_units.push_back(&u);
            }
        } else {
            if (!select_monolithic_units(scan, true, selected_units,
                    selected_foreign_defined_symbols)) {
                out.exit_code = 1;
                return out;
            }
        }

        merge_monolithic_compile_options(selected_units, opts, compiler_options, lpm);
        std::string primary_origin = !selected_units.empty()
            ? selected_units[0]->origin
            : (!fortran_files.empty() ? fortran_files[0] : opts.arg_files[0]);
        LCompilers::ASR::TranslationUnit_t *merged_tu = nullptr;
        int merge_err = merge_monolithic_asr_units(std::move(selected_units),
            selected_foreign_defined_symbols, compiler_options, fe, lm,
            diagnostics, merged_tu);
        if (merge_err) {
            out.exit_code = merge_err;
            return out;
        }
        out.asr = merged_tu;
        out.primary_file = std::move(primary_origin);
        return out;
    }
#endif

    LCompilers::Result<LCompilers::ASR::TranslationUnit_t *> res =
        assemble_monolithic_asr(fortran_files, opts, compiler_options, fe, lm,
            diagnostics);
    std::cerr << diagnostics.render(lm, compiler_options);
    out.has_error_w_cc = compiler_options.continue_compilation && diagnostics.has_error();
    if (!res.ok || (!compiler_options.continue_compilation && diagnostics.has_error())) {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        out.exit_code = parse_err_code;
        return out;
    }
    out.asr = res.result;
    out.primary_file = fortran_files[0];
    return out;
}

template <typename Fn>
int run_for_each_file(
        const LCompilers::CommandLineInterface::LFortranCommandLineOpts &opts,
        const CompilerOptions &base_co,
        const char *option_name,
        Fn &&fn) {
    if (!check_fortran_source_inputs_only(opts.arg_files, option_name)) {
        return 1;
    }
    int result = 0;
    for (const std::string &arg_file : opts.arg_files) {
        CompilerOptions file_co = base_co;
        CompilerOptions inferred = opts.compiler_options_for_file(arg_file);
        file_co.fixed_form = inferred.fixed_form;
        file_co.c_preprocessor = inferred.c_preprocessor;
        int file_result = fn(arg_file, file_co);
        if (file_result != 0) {
            if (result == 0) result = file_result;
            if (!base_co.continue_compilation) {
                break;
            }
        }
    }
    return result;
}

template <typename SingleFn>
int run_pre_asr_show(
        const LCompilers::CommandLineInterface::LFortranCommandLineOpts &opts,
        CompilerOptions &compiler_options,
        const char *option_name,
        SingleFn &&single_fn) {
    if (opts.arg_files.size() == 1
            && !is_known_non_fortran_source_or_ir(opts.arg_file)
            && !is_object_or_archive_file(opts.arg_file)) {
        return single_fn(opts.arg_file, compiler_options);
    }
    return run_for_each_file(opts, compiler_options, option_name,
        std::forward<SingleFn>(single_fn));
}

template <typename EmitFromTuFn, typename SingleFn>
int run_monolithic_or_separate_show(
        const LCompilers::CommandLineInterface::LFortranCommandLineOpts &opts,
        CompilerOptions &compiler_options,
        LCompilers::PassManager &lpm,
        const char *option_name,
        int parse_err_code,
        EmitFromTuFn &&emit_from_tu,
        SingleFn &&single_fn) {
    if (should_use_monolithic_show(opts, compiler_options)) {
        LCompilers::FortranEvaluator fe(compiler_options);
        LCompilers::LocationManager lm;
        LCompilers::diag::Diagnostics diagnostics;
        MonolithicShowASR loaded = load_monolithic_asr_for_show(
            opts, compiler_options, lpm, fe, lm, diagnostics,
            option_name, parse_err_code);
        if (loaded.exit_code != 0) return loaded.exit_code;
        diagnostics.diagnostics.clear();
        return emit_from_tu(fe, lm, diagnostics, loaded);
    }
    if (opts.arg_files.size() > 1) {
        return run_for_each_file(opts, compiler_options, option_name,
            [&](const std::string &f, CompilerOptions &file_co) {
                LCompilers::PassManager file_pm = lpm;
                return single_fn(f, file_pm, file_co);
            });
    }
    if (!opts.from_asr
            && !check_fortran_source_inputs_only(opts.arg_files, option_name)) {
        return 1;
    }
    return single_fn(opts.arg_file, lpm, compiler_options);
}

int emit_rendered_string_result(
        const LCompilers::Result<std::string> &res,
        LCompilers::LocationManager &lm,
        LCompilers::diag::Diagnostics &diagnostics,
        const CompilerOptions &compiler_options,
        bool propagate_cc_error = false,
        bool prior_error_w_cc = false) {
    std::cerr << diagnostics.render(lm, compiler_options);
    if (res.ok) {
        std::cout << res.result;
        if (propagate_cc_error) {
            return prior_error_w_cc
                || (compiler_options.continue_compilation && diagnostics.has_error());
        }
        return 0;
    }
    LCOMPILERS_ASSERT(diagnostics.has_error())
    return 1;
}

} // namespace

int compile_to_binary_fortran(const std::string &infile,
        const std::string &outfile,
        CompilerOptions &compiler_options, LCompilers::PassManager& pass_manager) {
    std::string input = read_file_ok(infile);

    LCompilers::FortranEvaluator fe(compiler_options);
    LCompilers::LocationManager lm;
    LCompilers::diag::Diagnostics diagnostics;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::Result<std::string> src = fe.get_fortran(input, lm, diagnostics, pass_manager);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (!src.ok || diagnostics.has_error()) {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }

    std::string in_file = temp_dir.file(
        std::filesystem::path(outfile).filename().string() + ".f90");
    {
        std::ofstream out;
        out.open(in_file);
        out << src.result;
    }

    std::string cmd = "gfortran -fno-backtrace"
        + relocation_model_flag(compiler_options.relocation_model)
        + " -o " + quote_path(outfile) + " -c " + quote_path(in_file);
    if (!compiler_options.po.mod_files_dir.empty()) {
        cmd += " -J " + quote_path(compiler_options.po.mod_files_dir.string());
    }
    int err = system(cmd.c_str());
    if (err) {
        std::cout << "The command '" + cmd + "' failed." << std::endl;
        return 11;
    }
    return 0;
}

static bool check_external_linker_options(const std::string &linker_crt,
        const std::string &sysroot)
{
    if (linker_crt.empty() && sysroot.empty()) {
        return true;
    }
    std::cerr << "error: " << (linker_crt.empty() ? "--sysroot=" + sysroot
                                                  : "--linker-crt=" + linker_crt)
              << " is only supported with the built-in Linux ELF LLD linker\n";
    return false;
}

// The `File` inputs are objects, archives or other files for the linker,
// in command line order with the libraries and linker arguments
// outfile will become the executable
int link_executable(const std::vector<LCompilers::LinkInput> &inputs,
    const std::string &outfile,
    bool time_report,
    const std::string &runtime_library_dir, Backend backend,
    bool static_executable, bool shared_executable,
    std::string linker, std::string linker_path, bool kokkos,
    bool verbose,
    const std::vector<std::string> &emscripten_settings,
    CompilerOptions &compiler_options,
    const std::string &linker_crt,
    const std::string &sysroot)
{
    /*
    The `gcc` line for dynamic linking that is constructed below:

    gcc -o $outfile $infile \
        -Lsrc/runtime -Wl,-rpath=src/runtime -llfortran_runtime

    is equivalent to the following:

    ld -o $outfile $infile \
        -Lsrc/runtime -rpath=src/runtime -llfortran_runtime \
        -dynamic-linker /lib64/ld-linux-x86-64.so.2  \
        /usr/lib/x86_64-linux-gnu/Scrt1.o /usr/lib/x86_64-linux-gnu/libc.so

    and this for static linking:

    gcc -static -o $outfile $infile \
        -Lsrc/runtime -Wl,-rpath=src/runtime -llfortran_runtime_static

    is equivalent to:

    ld -o $outfile $infile \
        -Lsrc/runtime -rpath=src/runtime -llfortran_runtime_static \
        /usr/lib/x86_64-linux-gnu/crt1.o /usr/lib/x86_64-linux-gnu/crti.o \
        /usr/lib/x86_64-linux-gnu/libc.a \
        /usr/lib/gcc/x86_64-linux-gnu/7/libgcc_eh.a \
        /usr/lib/x86_64-linux-gnu/libc.a \
        /usr/lib/gcc/x86_64-linux-gnu/7/libgcc.a \
        /usr/lib/x86_64-linux-gnu/crtn.o

    This was tested on Ubuntu 18.04.

    The `gcc` and `ld` approaches are equivalent except:

    1. The `gcc` command knows how to find and link the `libc` library,
       while in `ld` we must do that manually
    2. For dynamic linking, we must also specify the dynamic linker for `ld`

    Notes:

    On Linux the LLVM backend does this link itself, with LLD linked into
    the lfortran binary. LLD does not search the C runtime the way a
    compiler driver does, so the driver locates the startup objects, the
    dynamic linker, libc and libgcc and passes them to LLD. `--linker=clang`
    or `--linker=gcc` (or `LFORTRAN_LINKER`) still selects the external
    driver. On macOS (LLVM 15 and newer) LLD's Mach-O port links against
    the SDK that xcrun selects, like Apple's clang; `--linker=clang` selects
    Apple's driver and linker. Windows keeps `link.exe`.
    * If we ship our own libc (such as musl), then we know how to find it
      and link it, which mitigates the issue 1.
    * If we link `musl` statically, then issue 2. does not apply.
    * If we link `musl` dynamically, then we have to find the dynamic
      linker (doable), which mitigates the issue 2.

    One way to find the default dynamic linker is by:

        $ readelf -e /bin/bash | grep ld-linux
            [Requesting program interpreter: /lib64/ld-linux-x86-64.so.2]

    There are probably simpler ways.
    */

    auto t1 = std::chrono::high_resolution_clock::now();
#ifdef HAVE_LFORTRAN_LLVM
    std::string t = (compiler_options.target == "")
        ? LCompilers::apply_macos_deployment_target(
            LCompilers::LLVMEvaluator::get_default_target_triple())
        : compiler_options.target;
#else
    std::string t = (compiler_options.platform == LCompilers::Platform::Windows) ? "x86_64-pc-windows-msvc" : compiler_options.target;
#endif

    size_t dot_index = outfile.find_last_of(".");
    std::string file_name = outfile.substr(0, dot_index);
    std::vector<std::string> infiles, lib_dirs, libraries;
    for (const LCompilers::LinkInput &input : inputs) {
        if (input.kind == LCompilers::LinkInput::Kind::File) {
            infiles.push_back(input.value);
        } else if (input.kind == LCompilers::LinkInput::Kind::LibraryDir) {
            lib_dirs.push_back(input.value);
        } else if (input.kind == LCompilers::LinkInput::Kind::Library) {
            libraries.push_back(input.value);
        }
    }
    const std::string ordered_link_args = driver_link_args(inputs);
    if(static_executable && shared_executable) {
        std::cout << "Cannot use static_executable and shared_executable together" << std::endl;
        return 10;
    }
    const bool static_library_search = static_executable
        && compiler_options.platform != LCompilers::Platform::macOS_Intel
        && compiler_options.platform != LCompilers::Platform::macOS_ARM
        && compiler_options.platform != LCompilers::Platform::macOS_PowerPC;
    if (backend == Backend::llvm || backend == Backend::mlir) {
        std::string run_cmd = "", compile_cmd = "";
        bool device_driver_links = false;
        std::vector<std::string> lld_extra_objects;
        std::vector<std::string> lld_extra_libs;
        std::string lld_runtime_lib = "lfortran_runtime";
        std::string resolved_openmp_lib_dir;
        if (compiler_options.openmp) {
            resolved_openmp_lib_dir = resolve_openmp_lib_dir(
                compiler_options.openmp_lib_dir, runtime_library_dir,
                compiler_options.platform);
        }
        std::vector<std::string> coarray_archives;
        if (compiler_options.po.coarray
                && !user_provided_caffeine_lib(infiles, libraries)) {
            std::string coarray_dir = resolve_coarray_lib_dir(
                compiler_options.coarray_lib_dir, runtime_library_dir);
            if (!coarray_dir.empty()) {
                std::error_code ec;
                std::filesystem::path cdir(coarray_dir);
                std::filesystem::path caf_lib = cdir / "libcaffeine-smp-seq.a";
                if (std::filesystem::is_regular_file(caf_lib, ec)) {
                    coarray_archives.push_back(caf_lib.string());
                    std::filesystem::path gasnet_lib = cdir / "libgasnet-smp-seq.a";
                    if (std::filesystem::is_regular_file(gasnet_lib, ec)) {
                        coarray_archives.push_back(gasnet_lib.string());
                    }
                }
            }
        }
        if (t == "x86_64-pc-windows-msvc") {
            compile_cmd = "link /NOLOGO /OUT:" + outfile + " "
                + LCompilers::msvc_link_args(inputs);
            compile_cmd += runtime_library_dir + "\\lfortran_runtime_static.lib";
            if (compiler_options.openmp) {
                if (!resolved_openmp_lib_dir.empty()) {
                    compile_cmd += " /LIBPATH:" + quote_path(resolved_openmp_lib_dir);
                }
                compile_cmd += " libomp.lib";
            }
            run_cmd = outfile;
        } else if (LCompilers::startswith(t, "wasm")) {
            std::string CC, options, runtime_lib;
            if (LCompilers::endswith(t, "wasi")) {
                char* wasi_sdk_path = std::getenv("WASI_SDK_PATH");
                if (wasi_sdk_path == nullptr) {
                    std::cerr << "WASI_SDK_PATH must be defined to use llvm->wasm\n";
                    return 11;
                }
                CC = std::string(wasi_sdk_path) + "/bin/clang";
                options = " --target=wasm32-wasi -nostartfiles -Wl,--entry=_start -Wl,-lwasi-emulated-process-clocks";
                runtime_lib = "lfortran_runtime_wasm_wasi.o";
                compile_cmd = CC + options + " -o " + outfile + " ";
            } else if (LCompilers::endswith(t, "emscripten")) {
                char* emsdk_path = std::getenv("EMSDK_PATH");
                if (emsdk_path == nullptr) {
                    std::cerr << "EMSDK_PATH must be defined to use llvm->wasm\n";
                    return 11;
                }
                CC = std::string(emsdk_path) + "/upstream/emscripten/emcc";
                options = lcli::emscripten_link_options(emscripten_settings);
                if (!compiler_options.emcc_embed.empty()) {
                    options += " --embed-file " + compiler_options.emcc_embed;
                }
                runtime_lib = "lfortran_runtime_wasm_emcc.o";
                compile_cmd = CC + options + " -o " + outfile +
                     (compiler_options.wasm_html ? ".html " : " ");
            } else {
                std::cerr << "Unsupported target: " << t << std::endl;
                return 10;
            }
            compile_cmd += wasm_link_args(inputs,
                runtime_library_dir + "/" + runtime_lib);
        } else {
            std::string CC{""};
            std::string base_path = "\"" + runtime_library_dir + "\"";
            std::string options;
            std::string runtime_lib = "lfortran_runtime";

            if (!linker_path.empty()) {
                CC = linker_path;
            } else if (char *env_path = std::getenv("LFORTRAN_LINKER_PATH")) {
                CC = env_path;
            }

            if (!CC.empty() && CC.back() != '/') {
                // TODO: Fix the path usage for Windows
                CC += "/";
            }
            std::string linker_dir = CC;

            if (!linker.empty()) {
                CC += linker;
            } else if (char *env_linker = std::getenv("LFORTRAN_LINKER")) {
                CC += env_linker;
            } else {
                // Linux and macOS use the built-in LLD linker. This command
                // is the external driver, used when --linker selects one or
                // the build has no LLD.
                CC += "clang";
            }

            if (compiler_options.target != "" &&
                    CC.find("clang" ) != std::string::npos) {
                options = " -target " + compiler_options.target;
            }

            if (static_executable) {
                if (compiler_options.platform != LCompilers::Platform::macOS_Intel
                && compiler_options.platform != LCompilers::Platform::macOS_ARM
                && compiler_options.platform != LCompilers::Platform::macOS_PowerPC) {
                    options += " -static ";
                }
                runtime_lib = "lfortran_runtime_static";
            }
            if (shared_executable) {
                options += " -shared ";
            }
            compile_cmd = CC + options + " -o " + outfile + ordered_link_args;
            for (const auto &archive : coarray_archives) {
                compile_cmd += " " + quote_path(archive);
                lld_extra_objects.push_back(archive);
            }
            compile_cmd += " -L"
                + base_path + " -Wl,-rpath," + base_path;
            compile_cmd += " -l" + runtime_lib + " -lm";
            if (!coarray_archives.empty()
                    && compiler_options.platform != LCompilers::Platform::macOS_Intel
                    && compiler_options.platform != LCompilers::Platform::macOS_ARM
                    && compiler_options.platform != LCompilers::Platform::macOS_PowerPC) {
                compile_cmd += " -lrt";
                lld_extra_libs.push_back("-lrt");
            }
            lld_runtime_lib = runtime_lib;
            if (compiler_options.openmp) {
                if (!resolved_openmp_lib_dir.empty()) {
                    std::string quoted_omp_dir = quote_path(resolved_openmp_lib_dir);
                    compile_cmd += " -L" + quoted_omp_dir;
                    if (!static_executable) {
                        compile_cmd += " -Wl,-rpath," + quoted_omp_dir;
                    }
                }
                compile_cmd += " -lomp";
            }
            if (compiler_options.gpu_backend == "metal") {
                // Compile the Metal runtime and link it
                std::string metal_runtime_src = runtime_library_dir
                    + "/../libasr/runtime/lfortran_gpu_metal.m";
                std::string metal_runtime_obj
                    = temp_dir.file(TEMP_LINK_DIR, "lfortran_gpu_metal.o");
                // Use the clang of the linker path: the first clang on PATH
                // (e.g. LLVM's clang in a Conda environment) may not know the
                // macOS SDK and its Metal framework.
                std::string metal_compile_cmd = linker_dir
                    + "clang -c -O2 -fobjc-arc"
                    " -o " + quote_path(metal_runtime_obj)
                    + " " + metal_runtime_src;
                int metal_err = system(metal_compile_cmd.c_str());
                if (metal_err) {
                    std::cerr << "Failed to compile Metal runtime: "
                        << metal_compile_cmd << std::endl;
                    return 10;
                }
                compile_cmd += " " + quote_path(metal_runtime_obj)
                    + " -framework Metal -framework Foundation";
            }
            if (compiler_options.gpu_backend == "cuda") {
                // Collect CUDA kernel source from embedded object metadata.
                // Each object contributes its own translation unit, and
                // legacy sidecars remain as a fallback for older builds.
                std::vector<std::string> cuda_sources;
                std::set<std::string> seen_cuda_sidecars;
                for (auto &s : infiles) {
                    if (!append_cuda_source_from_input(
                            s, seen_cuda_sidecars, cuda_sources)) {
                        return 10;
                    }
                }
                for (auto &library_name : libraries) {
                    if (!append_cuda_source_from_library(library_name, lib_dirs,
                            compiler_options.platform, static_library_search,
                            seen_cuda_sidecars, cuda_sources)) {
                        return 10;
                    }
                }
                if (cuda_sources.empty()) {
                    cuda_sources.push_back(compiler_options.gpu_cuda_source);
                }

                // Write every unique CUDA fragment to a temp .cu file. Each
                // translation unit compiles separately so its local
                // declarations stay local and identical definitions do not
                // collide when archive members are aggregated at link time.
                bool emulate_cpu = compiler_options.gpu_cpu_emulation;
                bool hip = compiler_options.gpu_hip;
                std::string runtime_dir = runtime_library_dir
                    + "/../libasr/runtime";
                // The CPU emulation of the CUDA runtime API, or its HIP
                // implementation, comes first, so that its cuda_runtime.h is
                // the one the GPU runtime finds.
                std::string runtime_include = (emulate_cpu
                        ? " -I" + runtime_dir + "/cuda_cpu"
                        : hip ? " -I" + runtime_dir + "/hip" : std::string())
                    + " -I" + runtime_dir;
                // Every fragment, the runtime and the native link share this
                // architecture; the CPU-emulation driver must not receive it.
                std::string device_cc = cuda_device_compiler_command(
                    compiler_options.device_compiler, emulate_cpu, hip,
                    compiler_options.gpu_arch);
                // The ROCm installation of the HIP driver: its headers build
                // the GPU runtime, and the program finds its HIP runtime
                // library there, without LD_LIBRARY_PATH.
                std::string hip_include_dir, hip_lib_dir;
                if (hip && !hip_toolkit_dirs(compiler_options.device_compiler,
                        hip_include_dir, hip_lib_dir)) {
                    std::cerr << "The HIP headers of the device compiler `"
                        << compiler_options.device_compiler << "` were not "
                        "found: hip/hip_runtime_api.h is not in the include "
                        "directory of its ROCm installation" << std::endl;
                    return 10;
                }
                std::vector<std::string> cuda_kernel_objs;
                std::set<std::string> seen_cuda_fragments;
                size_t cuda_kernel_index = 0;
                for (const auto &cuda_source : cuda_sources) {
                    if (!seen_cuda_fragments.insert(cuda_source).second) {
                        continue;
                    }
                    std::string cuda_kernel_src = temp_dir.file(TEMP_LINK_DIR,
                        "lfortran_gpu_kernel_"
                        + std::to_string(cuda_kernel_index) + ".cu");
                    std::string cuda_kernel_obj = temp_dir.file(TEMP_LINK_DIR,
                        "lfortran_gpu_kernel_"
                        + std::to_string(cuda_kernel_index) + ".o");
                    {
                        std::ofstream cu_out(cuda_kernel_src);
                        cu_out << cuda_source;
                        cu_out.close();
                    }
                    // Compile the kernel .cu with the device compiler. When
                    // emulating, the device code is ordinary host C++, and
                    // the language has to be named explicitly because no host
                    // compiler knows the .cu suffix. The emulation runs the
                    // threads of a block one after another, so a
                    // __syncthreads() reports that it cannot be honoured.
                    // The HIP driver is named the language too, since the
                    // suffix is CUDA's.
                    // With --fast, the device code may use the fast
                    // approximations of division, square root and the
                    // transcendental functions, as the host code does (the
                    // fast-math flags of asr_to_llvm.cpp).
                    bool device_fast_math =
                        compiler_options.po.assume_no_runtime_errors()
                        && !compiler_options.po.no_fast_math
                        && !emulate_cpu && !hip;
                    std::string cuda_kernel_cmd = device_cc + " -c -O2"
                        + (device_fast_math ? " --use_fast_math" : "")
                        + (emulate_cpu ? runtime_include + " -x c++"
                            : hip ? std::string(" -x hip") : std::string())
                        + " -o " + quote_path(cuda_kernel_obj) + " "
                        + quote_path(cuda_kernel_src);
                    int cuda_err = system(cuda_kernel_cmd.c_str());
                    if (cuda_err) {
                        std::cerr << "Failed to compile CUDA kernel: "
                            << cuda_kernel_cmd << std::endl;
                        return 10;
                    }
                    cuda_kernel_objs.push_back(std::move(cuda_kernel_obj));
                    cuda_kernel_index++;
                }

                // Compile the GPU runtime. It is host C code that calls the
                // CUDA runtime API. Natively, the host C compiler builds it
                // against the headers of the device compiler's toolkit, and
                // the device compiler's link below adds the CUDA runtime
                // library. The CPU emulation builds it, and the emulation of
                // the API, with the host C++ driver that compiled the kernels,
                // so the language is named explicitly.
                std::vector<std::string> cuda_runtime_srcs = {
                    runtime_dir + "/lfortran_gpu_cuda.c"};
                if (emulate_cpu) {
                    cuda_runtime_srcs.push_back(
                        runtime_dir + "/cuda_cpu/cuda_cpu_runtime.c");
                }
                std::string cuda_rt_cmd_base;
                if (emulate_cpu) {
                    cuda_rt_cmd_base = device_cc + " -c -O2" + runtime_include
                        + " -x c";
                } else if (hip) {
                    // The HIP headers are C for the AMD platform, which the
                    // HIP driver otherwise names.
                    cuda_rt_cmd_base = get_c_compiler("cc") + " -c -O2"
                        + " -D__HIP_PLATFORM_AMD__" + runtime_include
                        + " -I\"" + hip_include_dir + "\"";
                } else {
                    std::string cuda_include = cuda_toolkit_include_dir(
                        compiler_options.device_compiler);
                    cuda_rt_cmd_base = get_c_compiler("cc") + " -c -O2"
                        + runtime_include
                        + (cuda_include.empty() ? ""
                            : " -I\"" + cuda_include + "\"");
                }
                // The runtime creates the context of the device before the
                // program unless it is asked to wait for the first CUDA call.
                if (compiler_options.gpu_lazy_init) {
                    cuda_rt_cmd_base += " -DLFORTRAN_GPU_LAZY_INIT";
                }
                if (compiler_options.gpu_overlap && !emulate_cpu && !hip
                        && LCompilers::gpu_overlap_arch_ok(
                            compiler_options.gpu_arch)) {
                    cuda_rt_cmd_base += " -DLFORTRAN_GPU_OVERLAP";
                }
                std::vector<std::string> cuda_runtime_objs;
                for (size_t i = 0; i < cuda_runtime_srcs.size(); i++) {
                    std::string cuda_runtime_obj = temp_dir.file(TEMP_LINK_DIR,
                        "lfortran_gpu_cuda_" + std::to_string(i) + ".o");
                    std::string cuda_rt_cmd = cuda_rt_cmd_base + " -o "
                        + quote_path(cuda_runtime_obj) + " "
                        + cuda_runtime_srcs[i];
                    int cuda_err = system(cuda_rt_cmd.c_str());
                    if (cuda_err) {
                        std::cerr << "Failed to compile CUDA runtime: "
                            << cuda_rt_cmd << std::endl;
                        return 10;
                    }
                    cuda_runtime_objs.push_back(std::move(cuda_runtime_obj));
                }

                if (emulate_cpu) {
                    // Everything is host code, so the ordinary host linker
                    // that was set up above does the link. That driver is a C
                    // one, so the C++ standard library the device translation
                    // unit was compiled against has to be named here, and the
                    // libraries the two objects need have to follow them:
                    // a linker that resolves in command line order looks no
                    // further back than the object that asks.
                    bool is_macos = compiler_options.platform
                            == LCompilers::Platform::macOS_Intel
                        || compiler_options.platform
                            == LCompilers::Platform::macOS_ARM
                        || compiler_options.platform
                            == LCompilers::Platform::macOS_PowerPC;
                    for (auto &cuda_kernel_obj : cuda_kernel_objs) {
                        compile_cmd += " " + quote_path(cuda_kernel_obj);
                    }
                    for (auto &cuda_runtime_obj : cuda_runtime_objs) {
                        compile_cmd += " " + quote_path(cuda_runtime_obj);
                    }
                    compile_cmd += std::string(is_macos ? " -lc++" : " -lstdc++")
                        + " -lm";
                    lld_extra_objects.insert(lld_extra_objects.end(),
                        cuda_kernel_objs.begin(), cuda_kernel_objs.end());
                    lld_extra_objects.insert(lld_extra_objects.end(),
                        cuda_runtime_objs.begin(), cuda_runtime_objs.end());
                    lld_extra_libs.push_back(is_macos ? "-lc++" : "-lstdc++");
                } else {
                    device_driver_links = true;
                    // The device compiler also drives the link, since it knows
                    // where its own device runtime lives.
                    compile_cmd = device_cc
                        + (static_library_search && !hip
                            ? " -Xcompiler=-static" : "")
                        + " -o " + outfile;
                    // The linker arguments: the HIP driver takes them as
                    // clang does, nvcc as -Xlinker. Without them an -rpath
                    // the program asked for was lost, and a program could
                    // load another build of a library than the one it was
                    // linked against.
                    for (const LCompilers::LinkInput &input : inputs) {
                        if (!hip && input.kind
                                == LCompilers::LinkInput::Kind::LinkerArg) {
                            compile_cmd += " -Xlinker " + quote_path(input.value);
                        } else {
                            compile_cmd += driver_link_args({input});
                        }
                    }
                    for (auto &cuda_kernel_obj : cuda_kernel_objs) {
                        compile_cmd += " " + quote_path(cuda_kernel_obj);
                    }
                    for (auto &cuda_runtime_obj : cuda_runtime_objs) {
                        compile_cmd += " " + quote_path(cuda_runtime_obj);
                    }
                    compile_cmd += " -L" + base_path
                        + " -Xlinker -rpath -Xlinker " + base_path
                        + " -l" + runtime_lib + " -lm";
                    if (hip && !hip_lib_dir.empty()) {
                        compile_cmd += " -Xlinker -rpath -Xlinker "
                            + hip_lib_dir;
                    }
                }
            }
            run_cmd = "./" + outfile;
        }
        std::string requested_linker = linker;
        if (requested_linker.empty()) {
            if (const char *env_linker = std::getenv("LFORTRAN_LINKER")) {
                requested_linker = env_linker;
            }
        }
#ifdef HAVE_LFORTRAN_LLVM
        std::string host_triple = LCompilers::LLVMEvaluator::get_default_target_triple();
#else
        std::string host_triple = t;
#endif
        // LLD links objects. A C, C++ or assembly source still has to be
        // compiled, which the external compiler driver does as part of its
        // link. Fortran and LLVM IR are already objects by the time they
        // reach this function.
        bool only_linker_inputs = true;
        for (const auto &infile : infiles) {
            if (!(LCompilers::endswith(infile, ".o")
                    || LCompilers::endswith(infile, ".obj")
                    || LCompilers::endswith(infile, ".a")
                    || LCompilers::endswith(infile, ".lib")
                    || LCompilers::endswith(infile, ".so")
                    || LCompilers::endswith(infile, ".dylib")
                    || LCompilers::endswith(infile, ".bc"))) {
                only_linker_inputs = false;
                break;
            }
        }
        bool use_lld = only_linker_inputs
            && !device_driver_links
            && compiler_options.gpu_backend != "metal"
            && lld_selected(t, host_triple, requested_linker);
        if (!use_lld && !check_external_linker_options(linker_crt, sysroot)) {
            return 10;
        }
        int err = 0;
        if (use_lld) {
#ifdef HAVE_LFORTRAN_LLD
            err = link_with_lld(inputs, lld_extra_objects, outfile,
                runtime_library_dir, lld_runtime_lib, static_executable,
                shared_executable, verbose, lld_extra_libs,
                resolved_openmp_lib_dir,
                compiler_options.openmp, t, linker_crt, sysroot);
#else
            err = 1;
#endif
        } else {
            if (verbose) {
                compile_cmd += " -v";
                std::cout << compile_cmd << std::endl;
            }
            err = system(compile_cmd.c_str());
        }
        if (err) {
            if (!use_lld) {
                std::cerr << "The command '" + compile_cmd + "' failed." << std::endl;
            }
            std::cerr << "Tip: If there is a linker issue, switch the linker "
                "using --linker=<CC> option or create an environment "
                "variable `export LFORTRAN_LINKER=<CC>`, where CC is "
                "lld, clang or gcc" << std::endl;
            std::cerr << "Also, if required use --linker-path=<PATH>, "
                "where PATH has location to look for the linker "
                "executable" << std::endl;
            if (compiler_options.openmp) {
                std::cerr << "Tip: If the OpenMP runtime library (libomp) "
                    "could not be found, specify its directory with "
                    "--openmp-lib-dir=<PATH> or set the environment variable "
                    "`export LFORTRAN_OPENMP_LIB_DIR=<PATH>`" << std::endl;
            }
            if (compiler_options.po.coarray) {
                std::cerr << "Tip: If the coarray runtime library (libcaffeine-smp-seq.a) "
                    "could not be found, specify its directory with "
                    "--coarray-lib-dir=<PATH> or set "
                    "`export LFORTRAN_COARRAY_LIB_DIR=<PATH>`, or pass "
                    "`--coarray-lib-dir=none` with explicit `-L/-lcaffeine` flags"
                    << std::endl;
            }
            return 10;
        }

#ifdef HAVE_RUNTIME_STACKTRACE
        if (compiler_options.emit_debug_info) {
            // TODO: Replace the following hardcoded part
            std::string cmd = "";
#ifdef HAVE_LFORTRAN_MACHO
            cmd += "dsymutil " + outfile + " && llvm-dwarfdump --debug-line "
                + outfile + ".dSYM > ";
#else
            cmd += "llvm-dwarfdump --debug-line " + outfile + " > ";
#endif
            std::string dwarf_scripts_path = LCompilers::LFortran::get_dwarf_scripts_dir();
            // `--keep-paths`: the runtime stacktrace prints these file
            // names (e.g. of INCLUDE files) as recorded in the line table,
            // relative to the directory of the compilation
            cmd += file_name + "_ldd.txt && (" + dwarf_scripts_path + "/dwarf_convert.py "
                + "--keep-paths " + file_name + "_ldd.txt " + file_name + "_lines.txt "
                + file_name + "_lines.dat && " + dwarf_scripts_path + "/dat_convert.py "
                + file_name + "_lines.dat)";
            int status = system(cmd.c_str());
            if ( status != 0 ) {
                std::cerr << "Error in creating the files used to generate "
                    "the debug information. This might be caused because either"
                    " `llvm-dwarfdump` or `Python` are not available. "
                    "Please activate the CONDA environment and compile again.\n";
                // `system()` reports a wait status, not an exit code. Returning
                // it unchanged would truncate it to its low 8 bits in `main()`,
                // so a missing `llvm-dwarfdump` (127 << 8 == 32512) would be
                // silently reported as a successful exit code of 0.
                int exit_status = LCompilers::LFortran::get_exit_status(status);
                return exit_status != 0 ? exit_status : 1;
            }
        }
#endif
    } else if (backend == Backend::c) {
        std::string CC = get_c_compiler("gcc");
        std::string cmd = CC + " -o " + outfile + ordered_link_args;
        std::string base_path = "\"" + runtime_library_dir + "\"";
        std::string runtime_lib = "lfortran_runtime";
        cmd += " -L" + base_path
            + " -Wl,-rpath," + base_path;
        cmd += " -l" + runtime_lib + " -lm";
        if (verbose) {
            std::cout << cmd << std::endl;
        }
        int err = system(cmd.c_str());
        if (err) {
            std::cout << "The command '" + cmd + "' failed." << std::endl;
            return 10;
        }
    } else if (backend == Backend::cpp) {
        std::string CXX = "g++";
        std::string options, post_options;
        if (static_executable) {
            options += " -static ";
        }
        if (shared_executable) {
            options += " -shared ";
        }
        if (compiler_options.openmp) {
            options += " -fopenmp ";
        }
        if (kokkos) {
            std::string kokkos_libdir = LCompilers::LFortran::get_kokkos_libdir();
            post_options += "-L" + kokkos_libdir + " -lkokkoscontainers "
                + "-lkokkoscore -ldl" + " -Wl,-rpath," + kokkos_libdir;
        }
        std::string base_path = "\"" + runtime_library_dir + "\"";
        std::string runtime_lib = "lfortran_runtime";
        if (static_executable) {
            runtime_lib = "lfortran_runtime_static";
        }
        std::string cmd = CXX + options + " -o " + outfile + ordered_link_args;
        cmd += " -L" + base_path + " -Wl,-rpath," + base_path;
        cmd += " -l" + runtime_lib + " " + post_options + " -lm";
        if (verbose) {
            std::cout << cmd << std::endl;
        }
        int err = system(cmd.c_str());
        if (err) {
            std::cout << "The command '" + cmd + "' failed." << std::endl;
            return 10;
        }
    } else if (backend == Backend::x86) {
        std::string cmd = "cp " + infiles[0] + " " + outfile;
        int err = system(cmd.c_str());
        if (err) {
            std::cout << "The command '" + cmd + "' failed." << std::endl;
            return 10;
        }
    } else if (backend == Backend::wasm) {
        // do nothing
    } else if (backend == Backend::fortran) {
        std::string cmd = "gfortran -o " + outfile + ordered_link_args;
        std::string base_path = "\"" + runtime_library_dir + "\"";
        std::string runtime_lib = "lfortran_runtime";
        cmd += " -L" + base_path
            + " -Wl,-rpath," + base_path;
        cmd += " -l" + runtime_lib + " -lm";
        if (verbose) {
            std::cout << cmd << std::endl;
        }
        int err = system(cmd.c_str());
        if (err) {
            std::cout << "The command '" + cmd + "' failed." << std::endl;
            return 10;
        }
    } else {
        LCOMPILERS_ASSERT(false);
        return 1;
    }

    if ( compiler_options.arg_o != "" ) {
        return 0;
    }

    std::string run_cmd = "";
    if (backend == Backend::wasm) {
        // for node version less than 16, we need to also provide flag --experimental-wasm-bigint
        run_cmd = "node --experimental-wasi-unstable-preview1 " + outfile + ".js";
    } else if (t == "x86_64-pc-windows-msvc") {
        run_cmd = outfile;
    } else if (LCompilers::startswith(t, "wasm")) {
        if (LCompilers::endswith(t, "wasi")) {
            run_cmd = "wasmtime --dir=. " + outfile;
        } else if (LCompilers::endswith(t, "emscripten")) {
            run_cmd = "node " + outfile +
                (compiler_options.wasm_html ? ".js" : "");
        }
    } else {
        run_cmd = "./" + outfile;
    }
    int err = system(run_cmd.c_str());
    if (err != 0) {
        if (0 < err && err < 256) {
            return err;
        } else {
            return LCompilers::LFortran::get_exit_status(err);
        }
    }

    auto t2 = std::chrono::high_resolution_clock::now();
    int64_t time_total = std::chrono::duration_cast<std::chrono::microseconds>(t2 - t1).count();
    if (time_report) {
        std::string message = "Linking time:  " + std::to_string(time_total / 1000) + "." + std::to_string(time_total % 1000) + " ms";
        compiler_options.po.vector_of_time_report.push_back(message);
    }

    return 0;
}

int emit_c_preprocessor(const std::string &infile, CompilerOptions &compiler_options)
{
    std::string input = read_file_ok(infile);
    if (!input.empty() && input.back() != '\n') {
        input.push_back('\n');
    }

    LCompilers::LFortran::CPreprocessor cpp(compiler_options);
    LCompilers::LocationManager lm;
    {
        LCompilers::LocationManager::FileLocations fl;
        fl.in_filename = infile;
        lm.files.push_back(fl);
        lm.file_ends.push_back(LCompilers::LFortran::source_offset(input.size()));
    }
    LCompilers::diag::Diagnostics diagnostics;
    LCompilers::Result<std::string> res = cpp.run(input, lm, cpp.macro_definitions, diagnostics);
    // Rendering applies the warning controls, which can promote a warning
    std::cerr << diagnostics.render(lm, compiler_options);
    if (!res.ok || diagnostics.has_error()) {
        return 1;
    }
    if(!compiler_options.arg_o.empty()) {
        std::ofstream fout(compiler_options.arg_o);
        fout << res.result;
    } else {
        std::cout << res.result;
    }
    return 0;
}

} // anonymous namespace

#ifdef HAVE_BUILD_TO_WASM

namespace wasm {

#define INITIALIZE_VARS CompilerOptions compiler_options; \
                        compiler_options.use_colors = true; \
                        compiler_options.indent = true; \
                        compiler_options.po.runtime_library_dir = LCompilers::LFortran::get_runtime_library_dir(); \
                        LCompilers::FortranEvaluator fe(compiler_options); \
                        LCompilers::LocationManager lm; \
                        LCompilers::diag::Diagnostics diagnostics; \
                        { \
                            LCompilers::LocationManager::FileLocations fl; \
                            fl.in_filename = "input"; \
                            fl.source = input; \
                            lm.files.push_back(fl); \
                            lm.file_ends.push_back(LCompilers::LFortran::source_offset(strlen(input))); \
                        }



std::string out;

extern "C" { // using extern "C" to prevent function name mangling

EMSCRIPTEN_KEEPALIVE char* emit_ast_from_source(char *input) {
    INITIALIZE_VARS;
    LCompilers::Result<std::string> r = fe.get_ast(input, lm, diagnostics);
    out = diagnostics.render(lm, compiler_options);
    if (r.ok) { out += r.result; }
    return &out[0];
}

EMSCRIPTEN_KEEPALIVE char* emit_ast_json_from_source(char *input) {
    INITIALIZE_VARS;
    compiler_options.po.json = true;
    LCompilers::FortranEvaluator fe2(compiler_options);
    LCompilers::Result<std::string> r = fe2.get_ast(input, lm, diagnostics);
    out = diagnostics.render(lm, compiler_options);
    if (r.ok) { out += r.result; }
    return &out[0];
}

EMSCRIPTEN_KEEPALIVE char* emit_asr_from_source(char *input) {
    INITIALIZE_VARS;
    LCompilers::Result<std::string> r = fe.get_asr(input, lm, diagnostics);
    out = diagnostics.render(lm, compiler_options);
    if (r.ok) { out += r.result; }
    return &out[0];
}

EMSCRIPTEN_KEEPALIVE char* emit_asr_json_from_source(char *input) {
    INITIALIZE_VARS;
    compiler_options.po.json = true;
    LCompilers::FortranEvaluator fe2(compiler_options);
    LCompilers::Result<std::string> r = fe2.get_asr(input, lm, diagnostics);
    out = diagnostics.render(lm, compiler_options);
    if (r.ok) { out += r.result; }
    return &out[0];
}

EMSCRIPTEN_KEEPALIVE char* emit_wat_from_source(char *input) {
    INITIALIZE_VARS;
    LCompilers::Result<std::string> r = fe.get_wat(input, lm, diagnostics);
    out = diagnostics.render(lm, compiler_options);
    if (r.ok) { out += r.result; }
    return &out[0];
}

EMSCRIPTEN_KEEPALIVE char* emit_cpp_from_source(char *input) {
    INITIALIZE_VARS;
    LCompilers::Result<std::string> r = fe.get_cpp(input, lm, diagnostics, 1);
    out = diagnostics.render(lm, compiler_options);
    if (r.ok) { out += r.result; }
    return &out[0];
}

EMSCRIPTEN_KEEPALIVE char* emit_c_from_source(char *input) {
    INITIALIZE_VARS;
    LCompilers::Result<std::string> r = fe.get_c(input, lm, diagnostics, 1);
    out = diagnostics.render(lm, compiler_options);
    if (r.ok) { out += r.result; }
    return &out[0];
}

// EMSCRIPTEN_KEEPALIVE char* emit_py_from_source(char *input) {
//     INITIALIZE_VARS;
//     LFortran::Result<std::string> r = fe.get_py(input, lm, diagnostics);
//     out = diagnostics.render(lm, compiler_options);
//     if (r.ok) { out += r.result; }
//     return &out[0];
// }

EMSCRIPTEN_KEEPALIVE char* emit_wasm_from_source(char *input) {
    INITIALIZE_VARS;
    LCompilers::Result<LCompilers::Vec<uint8_t>> r = fe.get_wasm(input, lm, diagnostics);
    if(r.ok){
        out = "0"; // exit code
        for (size_t i = 0; i < r.result.size(); i++) {
            out += "," + std::to_string(r.result[i]);
        }
    }
    else{
        out = "1"; // non-zero exit code
        out += "," + diagnostics.render(lm, compiler_options);
    }
    return &out[0];
}

}

} // namespace wasm

#endif

int main_app(int argc, char *argv[]) {
    int dirname_length;
    auto start_time = std::chrono::high_resolution_clock::now();
    LCompilers::LFortran::get_executable_path(LCompilers::binary_executable_path, dirname_length);
    LCompilers::LFortran::set_exec_path_and_mode(LCompilers::binary_executable_path, dirname_length);

    // TODO: This is now in compiler options and can be removed
    std::string runtime_library_dir = LCompilers::LFortran::get_runtime_library_dir();

    std::string rtlib_header_dir = LCompilers::LFortran::get_runtime_library_header_dir();
    Backend backend;
    std::string rtlib_c_header_dir = LCompilers::LFortran::get_runtime_library_c_header_dir();

    LCompilers::PassManager lfortran_pass_manager;

    lcli::LFortranCommandLineParser parser(argc, argv);
    try {
        parser.parse();
    } catch (const CLI::ParseError &e) {
        return parser.app.exit(e);
    } catch (const LCompilers::LCompilersException &e) {
        std::cerr << e.what() << std::endl;
        return 1;
    }
    for (const std::string &warning : parser.opts.option_warnings) {
        std::cerr << warning << std::endl;
    }

    CLI::App &fmt = *parser.fmt;
    CLI::App &kernel = *parser.kernel;
    CLI::App &mod = *parser.mod;
    CLI::App &pywrap = *parser.pywrap;
#ifdef WITH_LSP
    lsi::LanguageServerInterface &languageServerInterface = parser.languageServerInterface;
    CLI::App &server = *parser.server;
#endif // WITH_LSP

    lcli::LFortranCommandLineOpts &opts = parser.opts;
    CompilerOptions &compiler_options = opts.compiler_options;

    if (compiler_options.po.no_member_names &&
            (!compiler_options.po.clojure || !opts.show_asr)) {
        std::cerr << "error: --no-member-names requires "
            "--show-asr --clojure" << std::endl;
        return 1;
    }

    if (opts.from_asr) {
        if (opts.arg_backend != "llvm") {
            std::cerr << "error: direct ASR input currently supports only "
                "the LLVM backend" << std::endl;
            return 1;
        }
        if (opts.arg_E || opts.show_prescan || opts.show_tokens ||
                opts.show_ast || opts.show_ast_f90 ||
                compiler_options.lookup_name ||
                compiler_options.rename_symbol ||
                compiler_options.semantics_only ||
                opts.show_document_symbols || opts.show_errors ||
                opts.show_mlir || opts.show_llvm_from_mlir ||
                opts.show_asm || opts.show_wat || opts.show_cpp ||
                opts.show_c || opts.show_julia || opts.show_lean ||
                opts.show_fortran ||
                compiler_options.po.dump_all_passes ||
                compiler_options.po.dump_fortran) {
            std::cerr << "error: this frontend-only or non-LLVM output option "
                "cannot be used with direct ASR input" << std::endl;
            return 1;
        }
    }
    if (opts.verify_asr && !opts.from_asr) {
        std::cerr << "error: --verify-asr requires direct ASR input"
            << std::endl;
        return 1;
    }
    if (opts.verify_asr &&
            (opts.show_asr || opts.show_llvm || opts.arg_S || opts.arg_c ||
             !opts.arg_pass.empty() || !opts.skip_pass.empty())) {
        std::cerr << "error: --verify-asr cannot be combined with output or "
            "pass options" << std::endl;
        return 1;
    }

#ifdef HAVE_LFORTRAN_LLVM
    bool uses_llvm_target = opts.arg_backend == "llvm"
        || opts.arg_backend == "mlir";
    bool has_cpu_selection = !compiler_options.march.empty()
            || !compiler_options.mcpu.empty()
            || !compiler_options.mtune.empty();
    bool has_code_model = compiler_options.code_model
            != LCompilers::CodeModel::Default;
    if (has_cpu_selection && !uses_llvm_target) {
        std::cerr << "`--arch`, `--cpu`, and `--tune` require an LLVM-based backend"
                  << std::endl;
        return 1;
    }
    if (uses_llvm_target && (!compiler_options.target.empty()
            || has_cpu_selection || has_code_model || compiler_options.po.fast)) {
        try {
            LCompilers::resolve_llvm_target_config(compiler_options);
        } catch (const LCompilers::LCompilersException &e) {
            std::cerr << e.msg() << std::endl;
            return 1;
        }
    }
#else
    if (compiler_options.code_model != LCompilers::CodeModel::Default) {
        std::cerr << "`--code-model` requires the LLVM backend to be enabled. Recompile with `WITH_LLVM=yes`."
                  << std::endl;
        return 1;
    }
#endif

    lcompilers_commandline_options = "";
    for (int i=0; i<argc; i++) {
        std::string option = std::string(argv[i]);
        if (option != "lfortran" && (option.size() < 4 || option.substr(option.size() - 4) != ".f90")) {
            lcompilers_commandline_options += option + " ";
        }
    }

    lcompilers_unique_ID_separate_compilation = parser.opts.compiler_options.separate_compilation ? LCOMPILERS_UNIQUE_ID : "";
    if (parser.opts.compiler_options.separate_compilation) {
        compiler_options.po.intrinsic_symbols_mangling = true;
        compiler_options.po.intrinsic_module_name_mangling = true;
        compiler_options.po.skip_removal_of_unused_procedures_in_pass_array_by_data = true;
    }

    if (opts.arg_version) {
        std::string version = LFORTRAN_VERSION;
        std::cout << "LFortran version: " << version << std::endl;
        std::cout << "Status: alpha (expected to fail on third-party codes)" << std::endl;
        std::cout << "Platform: " << pf2s(compiler_options.platform) << std::endl;
#ifdef HAVE_LFORTRAN_LLVM
        std::cout << "LLVM: " << LCompilers::LLVMEvaluator::llvm_version() << std::endl;
        std::cout << "Default target: " << LCompilers::LLVMEvaluator::get_default_target_triple() << std::endl;
#endif
#ifdef WITH_LSP
        std::cout << "LSP Version: " << LCompilers::LanguageServerProtocol::LSP_VERSION
                  << std::endl;
        std::cout << "JSON_RPC Version: " << LCompilers::LanguageServerProtocol::JSON_RPC_VERSION
                  << std::endl;
#endif
        return 0;
    }
    temp_dir.keep(opts.save_temps);
    if (opts.clean_temp) {
        for (const std::string &dir : LCompilers::TempDir::remove_stale(TEMP_DIR_PREFIX)) {
            std::cout << "removed " << dir << std::endl;
        }
        return 0;
    }
    compiler_options.po.time_report = compiler_options.time_report;
#ifdef HAVE_INTERNAL_ALLOC_CHECK
    compiler_options.internal_alloc_check = true;
#endif

    if (opts.print_targets) {
#ifdef HAVE_LFORTRAN_LLVM
        LCompilers::LLVMEvaluator::print_targets();
        return 0;
#else
        std::cerr << "The --print-targets option requires the LLVM backend to be enabled. Recompile with `WITH_LLVM=yes`." << std::endl;
        return 1;
#endif
    }

    if (opts.print_c_include_dir) {
        std::cout << LCompilers::LFortran::get_c_include_dir() << std::endl;
        return 0;
    }

    if(opts.static_link && opts.shared_link) {
        std::cerr << "Options '--static' and '--shared' cannot be used together" << std::endl;
        return 1;
    }

    if (fmt) {
        if (CLI::NonexistentPath(opts.arg_fmt_file).empty()) {
            std:: cerr << "error: no such file or directory: " << "'" << opts.arg_fmt_file << "'" << std::endl;
            return 1;
        }

        return format(opts.arg_fmt_file, opts.arg_fmt_inplace, !opts.arg_fmt_no_color,
            opts.arg_fmt_indent, opts.arg_fmt_indent_unit, compiler_options);
    }

    if (kernel) {
#if defined(HAVE_LFORTRAN_XEUS) || defined(HAVE_LFORTRAN_LLVM)
        if (kernel.count("--parent") > 0 && (opts.arg_kernel_parent <= 0
                || !LCompilers::LFortran::jupyter::stop_with_parent(
                    opts.arg_kernel_parent, opts.arg_kernel_f))) {
            std::cerr << "error: process " << opts.arg_kernel_parent
                << " is not the parent of this kernel" << std::endl;
            return 1;
        }
        return LCompilers::LFortran::run_kernel(opts.arg_kernel_f, compiler_options,
            opts.arg_kernel_managed);
#else
        std::cerr << "The kernel subcommand requires the LLVM backend to be enabled. Recompile with `WITH_LLVM=yes`." << std::endl;
        return 1;
#endif
    }

    if (mod) {
        if (opts.arg_mod_show_asr) {
            Allocator al(1024*1024);
            LCompilers::ASR::TranslationUnit_t *asr;
            asr = LCompilers::LFortran::mod_to_asr(al, opts.arg_mod_file);
            std::cout << LCompilers::pickle(*asr, !opts.arg_mod_no_color, false, false, false) << std::endl;
            return 0;
        }
        return 0;
    }

    if (pywrap) {
        return python_wrapper(opts.arg_pywrap_file, opts.arg_pywrap_array_order,
            compiler_options);
    }

    if (opts.arg_backend == "llvm") {
        backend = Backend::llvm;
        lfortran_pass_manager.skip_llvm_backend_passes();
    } else if (opts.arg_backend == "c") {
        backend = Backend::c;
    } else if (opts.arg_backend == "cpp") {
        backend = Backend::cpp;
    } else if (opts.arg_backend == "x86") {
        backend = Backend::x86;
    } else if (opts.arg_backend == "wasm") {
        backend = Backend::wasm;
    } else if (opts.arg_backend == "fortran") {
        backend = Backend::fortran;
    } else if (opts.arg_backend == "mlir") {
        backend = Backend::mlir;
    } else if (opts.arg_backend == "lean") {
        backend = Backend::lean;
    } else {
        std::cerr << "The backend must be one of: llvm, c, cpp, x86, wasm, fortran, mlir, lean." << std::endl;
        return 1;
    }

#ifdef WITH_LSP
    if (server) {
        try {
            languageServerInterface.serve();
        } catch (const LCompilers::LCompilersException &e) {
            std::cerr << e.what() << std::endl;
            return 1;
        } catch (const std::exception &e) {
            std::cerr << "Caught unhandled exception: " << e.what() << std::endl;
            return 1;
        }
        return 0;
    }
#endif

    if (opts.arg_files.size() == 0) {
#ifdef HAVE_LFORTRAN_LLVM
        // The kernel's output is not a terminal: it colors what this
        // prompt would.
        std::vector<std::string> kernel_arguments(argv + 1, argv + argc);
        kernel_arguments.push_back(compiler_options.use_colors
            ? "--color=always" : "--color=never");
        return prompt(opts.arg_v, opts.connect, kernel_arguments);
#else
        std::cerr << "Interactive prompt requires the LLVM backend to be enabled. Recompile with `WITH_LLVM=yes`." << std::endl;
        return 1;
#endif
    }


    for (const std::string &arg_file : opts.arg_files) {
        if (CLI::NonexistentPath(arg_file).empty()) {
            std::cerr << "error: no such file or directory: '" + arg_file + "'" << std::endl;
            return 1;
        }
    }

    if ((opts.arg_c || opts.arg_S || opts.arg_E) && opts.arg_files.size() > 1
            && !compiler_options.arg_o.empty()) {
        std::cerr << "error: cannot specify -o with -c, -S or -E with multiple files"
                  << std::endl;
        return 1;
    }

    std::string outfile;
    std::filesystem::path basename = std::filesystem::path(opts.arg_file).filename();
    if (compiler_options.arg_o.size() > 0) {
        outfile = compiler_options.arg_o;
    } else if (opts.arg_S) {
        outfile = basename.replace_extension(".s").string();
    } else if (opts.arg_c) {
        outfile = basename.replace_extension(".o").string();
    } else if (opts.show_prescan) {
        outfile = basename.replace_extension(".prescan").string();
    } else if (opts.show_tokens) {
        outfile = basename.replace_extension(".tokens").string();
    } else if (opts.show_ast) {
        outfile = basename.replace_extension(".ast").string();
    } else if (opts.show_asr) {
        outfile = basename.replace_extension(".asr").string();
    } else if (opts.show_llvm) {
        outfile = basename.replace_extension(".ll").string();
    } else if (opts.show_wat) {
        outfile = basename.replace_extension(".wat").string();
    } else if (opts.show_julia) {
        outfile = basename.replace_extension(".jl").string();
    } else if (opts.show_lean) {
        outfile = basename.replace_extension(".lean").string();
    } else {
        #ifdef _WIN32
            outfile = basename.replace_extension(".exe").string();
        #else
            outfile = basename.replace_extension(".out").string();
        #endif
    }

    lfortran_pass_manager.parse_pass_arg(opts.arg_pass, opts.skip_pass);
    if (compiler_options.po.dump_fortran || compiler_options.po.dump_all_passes) {
        const char *dump_opt_name = compiler_options.po.dump_all_passes
            ? "--dump-passes" : "--dump-passes-f90";
        const bool is_terminating_show_or_compile_only =
            opts.arg_E || opts.show_prescan || opts.show_tokens
            || opts.show_ast || opts.show_ast_f90
            || compiler_options.rename_symbol || compiler_options.lookup_name
            || compiler_options.semantics_only || opts.verify_asr
            || opts.show_asr || opts.show_document_symbols || opts.show_errors
            || opts.show_llvm || opts.show_mlir || opts.show_llvm_from_mlir
            || opts.show_asm || opts.show_wat || opts.show_cpp || opts.show_c
            || opts.show_julia || opts.show_lean
            || opts.show_gpu_kernel_source || opts.show_fortran
            || opts.arg_S || opts.arg_c;
        if (should_use_monolithic_show(opts, compiler_options)) {
            CompilerOptions dump_co = compiler_options;
            LCompilers::PassManager dump_pm = lfortran_pass_manager;
            LCompilers::FortranEvaluator fe(dump_co);
            LCompilers::LocationManager lm;
            LCompilers::diag::Diagnostics diagnostics;
            MonolithicShowASR loaded = load_monolithic_asr_for_show(
                opts, dump_co, dump_pm, fe, lm, diagnostics,
                dump_opt_name, 1,
                /*allow_foreign_inputs=*/!is_terminating_show_or_compile_only);
            if (loaded.exit_code != 0) return loaded.exit_code;
            int err = dump_all_passes_from_tu(loaded.asr, lm, dump_co, dump_pm);
            if (err) return err;
        } else if (compiler_options.separate_compilation) {
            if (is_terminating_show_or_compile_only) {
                if (!check_fortran_source_inputs_only(opts.arg_files, dump_opt_name)) {
                    return 1;
                }
                if (opts.arg_files.size() > 1) {
                    std::cerr << "error: " << dump_opt_name
                        << " with --separate-compilation accepts a single input file"
                        << std::endl;
                    return 1;
                }
                CompilerOptions dump_co = compiler_options;
                LCompilers::PassManager dump_pm = lfortran_pass_manager;
                int err = dump_all_passes(opts.arg_file, dump_co, dump_pm);
                if (err) return err;
            } else {
                std::vector<std::string> dump_fortran_files;
                for (const std::string &f : opts.arg_files) {
                    if (!is_known_non_fortran_source_or_ir(f)
                            && !is_object_or_archive_file(f)) {
                        dump_fortran_files.push_back(f);
                    }
                }
                if (dump_fortran_files.empty()) {
                    check_fortran_source_inputs_only(opts.arg_files, dump_opt_name);
                    return 1;
                }
                if (dump_fortran_files.size() > 1) {
                    std::cerr << "error: " << dump_opt_name
                        << " with --separate-compilation accepts a single Fortran input file"
                        << std::endl;
                    return 1;
                }
                CompilerOptions dump_co = compiler_options;
                LCompilers::PassManager dump_pm = lfortran_pass_manager;
                int err = dump_all_passes(dump_fortran_files[0], dump_co, dump_pm);
                if (err) return err;
            }
        } else {
            if (!check_fortran_source_inputs_only(opts.arg_files, dump_opt_name)) {
                return 1;
            }
            CompilerOptions dump_co = compiler_options;
            LCompilers::PassManager dump_pm = lfortran_pass_manager;
            int err = dump_all_passes(opts.arg_file, dump_co, dump_pm);
            if (err) return err;
        }
        compiler_options.po.dump_all_passes = false;
        compiler_options.po.dump_fortran = false;
    }

    if (opts.arg_E) {
        return run_pre_asr_show(opts, compiler_options, "-E",
            emit_c_preprocessor);
    }

    if (opts.show_prescan) {
        return run_pre_asr_show(opts, compiler_options, "--show-prescan",
            emit_prescan);
    }
    if (opts.show_tokens) {
        return run_pre_asr_show(opts, compiler_options, "--show-tokens",
            [](const std::string &f, CompilerOptions &file_co) {
                return emit_tokens(f, false, file_co);
            });
    }
    if (opts.show_ast) {
        if (compiler_options.po.visualize && opts.arg_files.size() > 1) {
            std::cerr << "error: --visualize accepts a single input file" << std::endl;
            return 1;
        }
        return run_pre_asr_show(opts, compiler_options, "--show-ast",
            emit_ast);
    }
    if (opts.show_ast_f90) {
        return run_pre_asr_show(opts, compiler_options, "--show-ast-f90",
            emit_ast_f90);
    }
    lfortran_pass_manager.parse_pass_arg(opts.arg_pass, opts.skip_pass);
    if (compiler_options.rename_symbol) {
        if (opts.arg_files.size() > 1) {
            std::cerr << "error: --rename-symbol accepts a single input file" << std::endl;
            return 1;
        }
        return LCompilers::get_all_occurences(opts.arg_file, compiler_options);
    }
    if (compiler_options.lookup_name) {
        if (opts.arg_files.size() > 1) {
            std::cerr << "error: --lookup-name accepts a single input file" << std::endl;
            return 1;
        }
        return get_definitions(opts.arg_file, compiler_options);
    }
    if ( compiler_options.semantics_only ) {
        return run_monolithic_or_separate_show(opts, compiler_options,
            lfortran_pass_manager, "--semantics-only", 2,
            [](LCompilers::FortranEvaluator &, LCompilers::LocationManager &,
               LCompilers::diag::Diagnostics &, const MonolithicShowASR &loaded) {
                return static_cast<int>(loaded.has_error_w_cc);
            },
            [](const std::string &f, LCompilers::PassManager &, CompilerOptions &file_co) {
                return run_parser_and_semantics(f, file_co);
            });
    }
    if (opts.verify_asr) {
        if (opts.arg_files.size() > 1) {
            std::cerr << "error: --verify-asr accepts a single input file" << std::endl;
            return 1;
        }
        return verify_asr_input(opts.arg_file, compiler_options);
    }
    if (opts.show_asr) {
        if (opts.from_asr && opts.arg_files.size() > 1) {
            std::cerr << "error: '--show-asr' with direct ASR input accepts a "
                "single input file" << std::endl;
            return 1;
        }
        if (compiler_options.separate_compilation && compiler_options.po.visualize
                && opts.arg_files.size() > 1) {
            std::cerr << "error: --visualize accepts a single input file" << std::endl;
            return 1;
        }
        return run_monolithic_or_separate_show(opts, compiler_options,
            lfortran_pass_manager, "--show-asr", 2,
            [&](LCompilers::FortranEvaluator &, LCompilers::LocationManager &lm,
                LCompilers::diag::Diagnostics &, const MonolithicShowASR &loaded) {
                return emit_asr_from_tu(loaded.asr, lm, lfortran_pass_manager,
                    compiler_options, loaded.has_error_w_cc);
            },
            [&](const std::string &f, LCompilers::PassManager &pm, CompilerOptions &file_co) {
                return emit_asr(f, pm, file_co, opts.from_asr);
            });
    }
    if (opts.show_document_symbols) {
        if (opts.arg_files.size() > 1) {
            std::cerr << "error: --show-document-symbols accepts a single input file" << std::endl;
            return 1;
        }
        return get_symbols(opts.arg_file, compiler_options);
    }

    if (opts.show_errors) {
        if (opts.arg_files.size() > 1) {
            std::cerr << "error: --show-errors accepts a single input file" << std::endl;
            return 1;
        }
        return get_errors(opts.arg_file, compiler_options);
    }
    lfortran_pass_manager.use_default_passes();
    if (opts.show_llvm) {
#ifdef HAVE_LFORTRAN_LLVM
        if (opts.from_asr && opts.arg_files.size() > 1) {
            std::cerr << "error: '--show-llvm' with direct ASR input accepts a "
                "single input file" << std::endl;
            return 1;
        }
        return run_monolithic_or_separate_show(opts, compiler_options,
            lfortran_pass_manager, "--show-llvm", 1,
            [&](LCompilers::FortranEvaluator &fe, LCompilers::LocationManager &lm,
                LCompilers::diag::Diagnostics &diagnostics,
                const MonolithicShowASR &loaded) {
                LCompilers::Result<std::unique_ptr<LCompilers::LLVMModule>> llvm =
                    fe.get_llvm3(*loaded.asr, lfortran_pass_manager, diagnostics,
                        lm, loaded.primary_file, nullptr);
                std::cerr << diagnostics.render(lm, compiler_options);
                if (llvm.ok) {
                    std::cout << llvm.result->str();
                    return static_cast<int>(loaded.has_error_w_cc
                        || (compiler_options.continue_compilation && diagnostics.has_error()));
                }
                LCOMPILERS_ASSERT(diagnostics.has_error())
                return 1;
            },
            [&](const std::string &f, LCompilers::PassManager &pm, CompilerOptions &file_co) {
                return emit_llvm(f, pm, file_co, opts.from_asr);
            });
#else
        std::cerr << "The --show-llvm option requires the LLVM backend to be enabled. Recompile with `WITH_LLVM=yes`." << std::endl;
        return 1;
#endif
    }
    if (opts.show_mlir || opts.show_llvm_from_mlir) {
#ifdef HAVE_LFORTRAN_MLIR
        const char *opt_name = opts.show_mlir ? "--show-mlir" : "--show-llvm-from-mlir";
        return run_monolithic_or_separate_show(opts, compiler_options,
            lfortran_pass_manager, opt_name, 1,
            [&](LCompilers::FortranEvaluator &fe, LCompilers::LocationManager &lm,
                LCompilers::diag::Diagnostics &diagnostics,
                const MonolithicShowASR &loaded) {
                LCompilers::Result<std::unique_ptr<LCompilers::MLIRModule>> res =
                    fe.get_mlir(*(LCompilers::ASR::asr_t *)loaded.asr, diagnostics);
                std::cerr << diagnostics.render(lm, compiler_options);
                if (!res.ok) {
                    LCOMPILERS_ASSERT(diagnostics.has_error())
                    return 2;
                }
                std::cout << (opts.show_mlir ? res.result->mlir_str() : res.result->llvm_str());
                return 0;
            },
            [&](const std::string &f, LCompilers::PassManager &, CompilerOptions &file_co) {
                return handle_mlir(f, outfile, file_co,
                    opts.show_mlir, opts.show_llvm_from_mlir);
            });
#else
        std::cerr << "The `--show-mlir` option requires the MLIR backend to be "
            "enabled. Recompile with `WITH_MLIR=yes`." << std::endl;
        return 1;
#endif
    }
    if (opts.show_asm) {
#ifdef HAVE_LFORTRAN_LLVM
        return run_monolithic_or_separate_show(opts, compiler_options,
            lfortran_pass_manager, "--show-asm", 1,
            [&](LCompilers::FortranEvaluator &fe, LCompilers::LocationManager &lm,
                LCompilers::diag::Diagnostics &diagnostics,
                const MonolithicShowASR &loaded) {
                return emit_rendered_string_result(
                    fe.get_asm2(*loaded.asr, lfortran_pass_manager, diagnostics,
                        lm, loaded.primary_file),
                    lm, diagnostics, compiler_options);
            },
            emit_asm);
#else
        std::cerr << "The --show-asm option requires the LLVM backend to be enabled. Recompile with `WITH_LLVM=yes`." << std::endl;
        return 1;
#endif
    }
    if (opts.show_wat) {
        return run_monolithic_or_separate_show(opts, compiler_options,
            lfortran_pass_manager, "--show-wat", 1,
            [&](LCompilers::FortranEvaluator &fe, LCompilers::LocationManager &lm,
                LCompilers::diag::Diagnostics &diagnostics,
                const MonolithicShowASR &loaded) {
                return emit_rendered_string_result(
                    fe.get_wat2(*loaded.asr, diagnostics),
                    lm, diagnostics, compiler_options);
            },
            [](const std::string &f, LCompilers::PassManager &, CompilerOptions &file_co) {
                return emit_wat(f, file_co);
            });
    }
    if (opts.show_cpp) {
        return run_monolithic_or_separate_show(opts, compiler_options,
            lfortran_pass_manager, "--show-cpp", 1,
            [&](LCompilers::FortranEvaluator &fe, LCompilers::LocationManager &lm,
                LCompilers::diag::Diagnostics &diagnostics,
                const MonolithicShowASR &loaded) {
                return emit_rendered_string_result(
                    fe.get_cpp2(*loaded.asr, diagnostics, 1),
                    lm, diagnostics, compiler_options);
            },
            [](const std::string &f, LCompilers::PassManager &, CompilerOptions &file_co) {
                return emit_cpp(f, file_co);
            });
    }
    if (opts.show_c) {
        return run_monolithic_or_separate_show(opts, compiler_options,
            lfortran_pass_manager, "--show-c", 2,
            [&](LCompilers::FortranEvaluator &fe, LCompilers::LocationManager &lm,
                LCompilers::diag::Diagnostics &diagnostics,
                const MonolithicShowASR &loaded) {
                return emit_rendered_string_result(
                    fe.get_c3(*loaded.asr, diagnostics, lfortran_pass_manager, 1),
                    lm, diagnostics, compiler_options);
            },
            emit_c);
    }
    if (opts.show_julia) {
        return run_monolithic_or_separate_show(opts, compiler_options,
            lfortran_pass_manager, "--show-julia", 1,
            [&](LCompilers::FortranEvaluator &fe, LCompilers::LocationManager &lm,
                LCompilers::diag::Diagnostics &diagnostics,
                const MonolithicShowASR &loaded) {
                return emit_rendered_string_result(
                    fe.get_julia2(*loaded.asr, diagnostics),
                    lm, diagnostics, compiler_options);
            },
            [](const std::string &f, LCompilers::PassManager &, CompilerOptions &file_co) {
                return emit_julia(f, file_co);
            });
    }
    if (opts.show_lean) {
        return run_monolithic_or_separate_show(opts, compiler_options,
            lfortran_pass_manager, "--show-lean", 1,
            [&](LCompilers::FortranEvaluator &fe, LCompilers::LocationManager &lm,
                LCompilers::diag::Diagnostics &diagnostics,
                const MonolithicShowASR &loaded) {
                return emit_rendered_string_result(
                    fe.get_lean2(*loaded.asr, diagnostics,
                        std::filesystem::path(loaded.primary_file).filename().string()),
                    lm, diagnostics, compiler_options);
            },
            [](const std::string &f, LCompilers::PassManager &, CompilerOptions &file_co) {
                return emit_lean(f, file_co);
            });
    }
    // Some backends finish the executable without entering link_executable.
    if (backend != Backend::llvm && backend != Backend::mlir && !opts.arg_c && !opts.arg_S
            && !check_external_linker_options(opts.linker_crt, opts.sysroot)) {
        return 10;
    }
    if (backend == Backend::lean) {
        if (opts.arg_files.size() > 1) {
            std::cerr << "error: --backend=lean accepts a single input file\n";
            return 1;
        }
        if (opts.arg_c || opts.arg_S) {
            std::cerr << "error: --backend=lean cannot be combined with -c or -S\n";
            return 1;
        }
        bool to_file = !compiler_options.arg_o.empty();
        return emit_lean_exec(opts.arg_file, outfile, to_file, compiler_options);
    }
    if (opts.show_gpu_kernel_source) {
        return run_monolithic_or_separate_show(opts, compiler_options,
            lfortran_pass_manager, "--show-gpu-kernel", 2,
            [&](LCompilers::FortranEvaluator &fe, LCompilers::LocationManager &lm,
                LCompilers::diag::Diagnostics &diagnostics,
                const MonolithicShowASR &loaded) {
                return emit_rendered_string_result(
                    fe.get_gpu_kernel_source(*loaded.asr, diagnostics,
                        lfortran_pass_manager),
                    lm, diagnostics, compiler_options);
            },
            emit_gpu_kernel_source);
    }
    if (opts.show_fortran) {
        return run_monolithic_or_separate_show(opts, compiler_options,
            lfortran_pass_manager, "--show-fortran", 1,
            [&](LCompilers::FortranEvaluator &fe, LCompilers::LocationManager &lm,
                LCompilers::diag::Diagnostics &diagnostics,
                const MonolithicShowASR &loaded) {
                return emit_rendered_string_result(
                    fe.get_fortran2(*loaded.asr, diagnostics, lfortran_pass_manager),
                    lm, diagnostics, compiler_options,
                    /*propagate_cc_error=*/true, loaded.has_error_w_cc);
            },
            emit_fortran);
    }
    if (opts.arg_S) {
        if (backend == Backend::llvm) {
#ifdef HAVE_LFORTRAN_LLVM
            int result = 0;
            const bool single_file = opts.arg_files.size() == 1;
            for (const std::string &arg_file : opts.arg_files) {
                std::string file_outfile = single_file
                    ? outfile
                    : std::filesystem::path(arg_file).filename()
                          .replace_extension(".s").string();
                CompilerOptions file_co = compiler_options;
                file_co.po.vector_of_time_report.clear();
                CompilerOptions inferred = opts.compiler_options_for_file(arg_file);
                file_co.fixed_form = inferred.fixed_form;
                file_co.c_preprocessor = inferred.c_preprocessor;
                LCompilers::PassManager file_pm = lfortran_pass_manager;
                int file_result = compile_to_assembly_file(arg_file, file_outfile,
                    file_co.time_report, file_co, file_pm, opts.from_asr);
                if (file_co.time_report) {
                    compiler_options.po.vector_of_time_report.insert(
                        compiler_options.po.vector_of_time_report.end(),
                        file_co.po.vector_of_time_report.begin(),
                        file_co.po.vector_of_time_report.end());
                }
                if (file_result != 0) {
                    if (result == 0) result = file_result;
                    if (!compiler_options.continue_compilation) {
                        break;
                    }
                }
            }
            if (compiler_options.time_report) {
                auto end_time = std::chrono::high_resolution_clock::now();
                int64_t total_time = std::chrono::duration_cast<std::chrono::microseconds>(end_time - start_time).count();
                std::string message = "Total time: " + std::to_string(total_time / 1000) + "." + std::to_string(total_time % 1000) + " ms";
                compiler_options.po.vector_of_time_report.push_back(message);
                print_time_report(compiler_options.po.vector_of_time_report);
            }
            return result;
#else
            std::cerr << "The -S option requires the LLVM backend to be enabled. Recompile with `WITH_LLVM=yes`." << std::endl;
            return 1;
#endif
        } else if (backend == Backend::cpp) {
            std::cerr << "The C++ backend does not work with the -S option yet." << std::endl;
            return 1;
        } else {
            LCOMPILERS_ASSERT(false);
        }
    }
    if (opts.arg_c) {
        int result = 0;
        const bool single_file = opts.arg_files.size() == 1;
        for (const std::string &arg_file : opts.arg_files) {
            std::string file_outfile = single_file
                ? outfile
                : std::filesystem::path(arg_file).filename()
                      .replace_extension(".o").string();
            CompilerOptions file_co = compiler_options;
            file_co.po.vector_of_time_report.clear();
            CompilerOptions inferred = opts.compiler_options_for_file(arg_file);
            file_co.fixed_form = inferred.fixed_form;
            file_co.c_preprocessor = inferred.c_preprocessor;
            int file_result = 0;
            if (backend == Backend::llvm) {
#ifdef HAVE_LFORTRAN_LLVM
                LCompilers::ASRObjectCompileOptions asr_compile_opts =
                    build_asr_object_compile_options(file_co, opts);
                file_result = compile_src_to_object_file(arg_file, file_outfile,
                    file_co.time_report, false, file_co, lfortran_pass_manager,
                    opts.arg_c, nullptr, opts.from_asr, &asr_compile_opts);
#else
                std::cerr << "The -c option requires the LLVM backend to be enabled. Recompile with `WITH_LLVM=yes`." << std::endl;
                return 1;
#endif
            } else if (backend == Backend::c) {
                file_result = compile_to_object_file_c(arg_file, file_outfile,
                    opts.arg_v, false, rtlib_c_header_dir, lfortran_pass_manager,
                    file_co, opts.arg_c, nullptr);
            } else if (backend == Backend::cpp) {
                file_result = compile_to_object_file_cpp(arg_file, file_outfile,
                    opts.arg_v, false, true, rtlib_c_header_dir, file_co,
                    opts.arg_c, nullptr);
            } else if (backend == Backend::x86) {
                file_result = compile_to_binary_x86(arg_file, file_outfile,
                    file_co.time_report, file_co);
            } else if (backend == Backend::wasm) {
                file_result = compile_to_binary_wasm(arg_file, file_outfile,
                    file_co.time_report, file_co);
            } else if (backend == Backend::fortran) {
                file_result = compile_to_binary_fortran(arg_file, file_outfile,
                    file_co, lfortran_pass_manager);
            } else if (backend == Backend::mlir) {
#ifdef HAVE_LFORTRAN_MLIR
                file_result = handle_mlir(arg_file, file_outfile, file_co,
                    false, false);
#else
                std::cerr << "The -c option with `--backend=mlir` requires the "
                    "MLIR backend to be enabled. Recompile with `WITH_MLIR=yes`."
                    << std::endl;
                return 1;
#endif
            } else {
                throw LCompilers::LCompilersException("Unsupported backend.");
            }
            if (file_co.time_report) {
                compiler_options.po.vector_of_time_report.insert(
                    compiler_options.po.vector_of_time_report.end(),
                    file_co.po.vector_of_time_report.begin(),
                    file_co.po.vector_of_time_report.end());
            }
            if (file_result != 0) {
                if (result == 0) result = file_result;
                if (!compiler_options.continue_compilation) {
                    break;
                }
            }
        }
        if (compiler_options.time_report) {
            auto end_time = std::chrono::high_resolution_clock::now();
            int64_t total_time = std::chrono::duration_cast<std::chrono::microseconds>(end_time - start_time).count();
            std::string message = "Total time: " + std::to_string(total_time / 1000) + "." + std::to_string(total_time % 1000) + " ms";
            compiler_options.po.vector_of_time_report.push_back(message);
            print_time_report(compiler_options.po.vector_of_time_report);
        }
        return result;
    }

    int err_ = 0;
    std::vector<std::string> object_files;
    // The object for each input file, empty if there is none
    std::vector<std::string> file_objects;
    bool found_main = false;
    bool any_fortran_src = false;
    bool any_asr_src = false;
    std::unordered_set<std::string> used_temp_object_names;
    auto make_temp_object_file = [&](const std::string &path_hint) {
        std::string hint = path_hint;
        auto lparen = hint.rfind('(');
        if (lparen != std::string::npos && !hint.empty() && hint.back() == ')'
                && lparen + 1 < hint.size() - 1) {
            hint = hint.substr(lparen + 1, hint.size() - lparen - 2);
        }
        std::string stem = std::filesystem::path(hint).filename().stem().string();
        if (stem.empty()) {
            stem = "object";
        }
        std::string candidate = stem + ".o";
        std::string key = LCompilers::to_lower(candidate);
        if (used_temp_object_names.count(key)) {
            size_t suffix = 1;
            do {
                candidate = stem + "_" + std::to_string(suffix++) + ".o";
                key = LCompilers::to_lower(candidate);
            } while (used_temp_object_names.count(key));
        }
        used_temp_object_names.insert(key);
        return temp_dir.file(candidate);
    };

    std::vector<std::string> fortran_files;
    bool has_foreign_native_file = false;
    bool has_foreign_native_library = false;
    std::unordered_set<std::string> foreign_defined_symbols;
#ifdef HAVE_LFORTRAN_LLVM
    MonolithicLinkScanResult asr_scan;
    bool has_asr_objects = false;
    if (backend == Backend::llvm) {
        int scan_err = scan_monolithic_link_inputs(opts, compiler_options, asr_scan);
        if (scan_err) return scan_err;
        has_asr_objects = !asr_scan.direct_units.empty() || !asr_scan.archive_units.empty();
        has_foreign_native_file = asr_scan.has_foreign_native_file;
        has_foreign_native_library = asr_scan.has_foreign_native_library;
        foreign_defined_symbols = asr_scan.foreign_defined_symbols;
        for (const LCompilers::LinkInput &input : opts.link_inputs) {
            if (input.kind == LCompilers::LinkInput::Kind::File
                    && is_fortran_source_file(input.value)) {
                fortran_files.push_back(input.value);
            }
        }
    } else
#endif
    {
        for (const LCompilers::LinkInput &input : opts.link_inputs) {
            if (input.kind == LCompilers::LinkInput::Kind::Library) {
                has_foreign_native_library = true;
            } else if (input.kind == LCompilers::LinkInput::Kind::File) {
                if (is_fortran_source_file(input.value)) {
                    fortran_files.push_back(input.value);
                } else if (!(opts.from_asr && input.value == opts.arg_file)) {
                    has_foreign_native_file = true;
                }
            }
        }
    }

#ifdef HAVE_LFORTRAN_LLVM
    if (!compiler_options.separate_compilation && !opts.from_asr
            && backend == Backend::llvm && has_asr_objects) {
        if (!fortran_files.empty()) {
            LCompilers::FortranEvaluator src_fe(compiler_options);
            LCompilers::LocationManager src_lm;
            LCompilers::diag::Diagnostics src_diag;
            auto src_res = assemble_monolithic_asr(
                fortran_files, opts, compiler_options, src_fe, src_lm, src_diag);
            std::cerr << src_diag.render(src_lm, compiler_options);
            if (!src_res.ok || src_diag.has_error()) {
                LCOMPILERS_ASSERT(src_diag.has_error())
                return 1;
            }
            int mod_err = save_mod_files(*src_res.result, compiler_options, src_lm);
            if (mod_err) return mod_err;
            LCompilers::ASRObjectCompileOptions src_compile_opts =
                build_asr_object_compile_options(compiler_options, opts);
            std::string src_payload = LCompilers::save_asr_object_payload(
                *src_res.result, src_lm, fortran_files.size(), src_compile_opts);
            auto manifest_res = LCompilers::read_asr_object_manifest(src_payload);
            if (!manifest_res.ok) {
                std::cerr << "error: failed to build monolithic ASR metadata: "
                    << manifest_res.error.message << std::endl;
                return 1;
            }
            asr_scan.direct_units.push_back(MonolithicASRUnit{
                fortran_files[0], std::move(src_payload), std::move(manifest_res.result)});
            for (size_t idx = 0; idx < opts.link_inputs.size(); idx++) {
                if (opts.link_inputs[idx].kind == LCompilers::LinkInput::Kind::File
                        && is_fortran_source_file(opts.link_inputs[idx].value)) {
                    asr_scan.consumed_link_inputs[idx] = true;
                }
            }
        }

        std::unordered_set<std::string> selected_foreign_defined_symbols;
        std::vector<const MonolithicASRUnit *> selected_units;
        if (!select_monolithic_units(asr_scan, opts.shared_link, selected_units,
                selected_foreign_defined_symbols)) {
            return 1;
        }

        std::string whole_program_o;
        if (!selected_units.empty()) {
            merge_monolithic_compile_options(
                selected_units, opts, compiler_options, lfortran_pass_manager);
            if (opts.shared_link || has_foreign_native_file || has_foreign_native_library) {
                compiler_options.po.export_public_symbols = true;
                compiler_options.po.skip_removal_of_unused_procedures_in_pass_array_by_data = true;
            }
            if (opts.shared_link
                    && compiler_options.relocation_model == LCompilers::RelocationModel::Default) {
                compiler_options.relocation_model = LCompilers::RelocationModel::PIC;
            }
            whole_program_o = make_temp_object_file(selected_units[0]->origin);
            bool require_main = !opts.shared_link && !has_foreign_native_file;
            int merge_err = compile_merged_asr_units_to_object_file(
                std::move(selected_units), selected_foreign_defined_symbols,
                whole_program_o, compiler_options, lfortran_pass_manager,
                require_main);
            if (merge_err) return merge_err;
        }

        std::vector<LCompilers::LinkInput> link_inputs;
        bool placed_whole_program_o = false;
        for (size_t idx = 0; idx < opts.link_inputs.size(); idx++) {
            const LCompilers::LinkInput &input = opts.link_inputs[idx];
            if (asr_scan.consumed_link_inputs[idx]) {
                if (!placed_whole_program_o && !whole_program_o.empty()) {
                    placed_whole_program_o = true;
                    link_inputs.push_back({LCompilers::LinkInput::Kind::File, whole_program_o});
                }
                continue;
            }
            if (input.kind == LCompilers::LinkInput::Kind::File
                    && endswith(input.value, ".ll")) {
                std::string ll_o = make_temp_object_file(input.value);
                int ll_err = compile_llvm_to_object_file(
                    input.value, ll_o, compiler_options);
                if (ll_err) return ll_err;
                link_inputs.push_back({LCompilers::LinkInput::Kind::File, ll_o});
            } else if (input.kind == LCompilers::LinkInput::Kind::File) {
                std::string obj_path = LCompilers::startswith(input.value, "-")
                        || (!input.value.empty() && std::isdigit(
                            static_cast<unsigned char>(input.value[0])))
                    ? "./" + input.value : input.value;
                link_inputs.push_back({LCompilers::LinkInput::Kind::File, obj_path});
            } else {
                link_inputs.push_back(input);
            }
        }
        if (!placed_whole_program_o && !whole_program_o.empty()) {
            link_inputs.insert(link_inputs.begin(),
                {LCompilers::LinkInput::Kind::File, whole_program_o});
        }
        int status_code = link_executable(link_inputs, outfile,
            compiler_options.time_report, runtime_library_dir,
            backend, opts.static_link, opts.shared_link, opts.linker,
            opts.linker_path, true, opts.arg_v, opts.emscripten_settings,
            compiler_options, opts.linker_crt, opts.sysroot);
        auto end_time = std::chrono::high_resolution_clock::now();
        if (compiler_options.time_report) {
            int64_t total_time = std::chrono::duration_cast<std::chrono::microseconds>(
                end_time - start_time).count();
            std::string message = "Total time: " + std::to_string(total_time / 1000)
                + "." + std::to_string(total_time % 1000) + " ms";
            compiler_options.po.vector_of_time_report.push_back(message);
            print_time_report(compiler_options.po.vector_of_time_report);
        }
        return status_code;
    }
#endif // HAVE_LFORTRAN_LLVM

    bool use_monolithic_single_invocation =
        !compiler_options.separate_compilation
        && !opts.from_asr
        && !fortran_files.empty()
        && (backend == Backend::llvm || backend == Backend::c || backend == Backend::cpp);

    std::string monolithic_o;
    if (use_monolithic_single_invocation) {
        any_fortran_src = true;
        if (opts.shared_link || has_foreign_native_file || has_foreign_native_library) {
            compiler_options.po.export_public_symbols = true;
            compiler_options.po.skip_removal_of_unused_procedures_in_pass_array_by_data = true;
        }
        if (opts.shared_link
                && compiler_options.relocation_model == LCompilers::RelocationModel::Default) {
            compiler_options.relocation_model = LCompilers::RelocationModel::PIC;
        }
        monolithic_o = make_temp_object_file(fortran_files[0]);
        bool require_main = !opts.shared_link && !has_foreign_native_file;
        int mono_err = compile_monolithic_fortran_to_object_file(
            fortran_files, monolithic_o, opts, compiler_options,
            lfortran_pass_manager, backend, rtlib_c_header_dir, require_main,
            foreign_defined_symbols);
        if (mono_err) return mono_err;
        found_main = true;
    }

    bool placed_monolithic_o = false;
    for (const auto &arg_file : opts.arg_files) {
        int err = 0;
        std::string tmp_o;
        if (opts.from_asr && arg_file == opts.arg_file) {
            any_asr_src = true;
            tmp_o = make_temp_object_file(arg_file);
#ifdef HAVE_LFORTRAN_LLVM
            err = compile_src_to_object_file(arg_file, tmp_o,
                compiler_options.time_report, false, compiler_options,
                lfortran_pass_manager, true, &found_main, true);
#else
            std::cerr << "Compiling ASR files to object files requires the "
                "LLVM backend to be enabled. Recompile with `WITH_LLVM=yes`."
                << std::endl;
            return 1;
#endif
        } else if (is_fortran_source_file(arg_file)) {
            if (use_monolithic_single_invocation) {
                if (!placed_monolithic_o) {
                    placed_monolithic_o = true;
                    tmp_o = monolithic_o;
                    object_files.push_back(tmp_o);
                    file_objects.push_back(tmp_o);
                } else {
                    file_objects.push_back("");
                }
                continue;
            }
            any_fortran_src = true;
            CompilerOptions file_co = compiler_options;
            CompilerOptions inferred = opts.compiler_options_for_file(arg_file);
            file_co.fixed_form = inferred.fixed_form;
            file_co.c_preprocessor = inferred.c_preprocessor;
            if (backend == Backend::x86) {
                return compile_to_binary_x86(arg_file, outfile,
                        file_co.time_report, file_co);
            }
            if (backend != Backend::wasm) {
                tmp_o = make_temp_object_file(arg_file);
            }
            if (backend == Backend::llvm) {
#ifdef HAVE_LFORTRAN_LLVM
                err = compile_src_to_object_file(arg_file, tmp_o, file_co.time_report, false,
                    file_co, lfortran_pass_manager, true, &found_main);
#else
                std::cerr << "Compiling Fortran files to object files requires the LLVM backend to be enabled. Recompile with `WITH_LLVM=yes`." << std::endl;
                return 1;
#endif
            } else if (backend == Backend::cpp) {
                err = compile_to_object_file_cpp(arg_file, tmp_o, opts.arg_v, false,
                        true, rtlib_c_header_dir, file_co, true, &found_main);
            } else if (backend == Backend::c) {
                err = compile_to_object_file_c(arg_file, tmp_o, opts.arg_v,
                        false, rtlib_c_header_dir, lfortran_pass_manager, file_co, true, &found_main);
            } else if (backend == Backend::fortran) {
                err = compile_to_binary_fortran(arg_file, tmp_o, file_co, lfortran_pass_manager);
            } else if (backend == Backend::wasm) {
                err = compile_to_binary_wasm(arg_file, outfile,
                        file_co.time_report, file_co);
            } else if (backend == Backend::mlir) {
#ifdef HAVE_LFORTRAN_MLIR
                err = handle_mlir(arg_file, tmp_o, file_co, false, false);
#else
                std::cerr << "Compiling Fortran files to object files using "
                    "`--backend=mlir` requires the MLIR backend to be enabled. "
                    "Recompile with `WITH_MLIR=yes`." << std::endl;
                return 1;
#endif
            } else {
                throw LCompilers::LCompilersException("Backend not supported");
            }
        } else if (endswith(arg_file, ".ll")) {
            // this way we can execute LLVM IR files directly
#ifdef HAVE_LFORTRAN_LLVM
            tmp_o = make_temp_object_file(arg_file);
            err = compile_llvm_to_object_file(arg_file, tmp_o, compiler_options);
            if (err) return err;
#else
            std::cerr << "Compiling LLVM IR to object files requires the LLVM backend to be enabled. Recompile with `WITH_LLVM=yes`." << std::endl;
            return 1;
#endif
        } else {
            // assume it's an object file; a name that starts with `-` (given
            // after `--`) would be an option of the linker, and one that
            // starts with a digit the size of a forwarded GNU ld `-G`
            tmp_o = LCompilers::startswith(arg_file, "-")
                    || (!arg_file.empty() && std::isdigit(
                        static_cast<unsigned char>(arg_file[0])))
                ? "./" + arg_file : arg_file;
        }
        if (err && !compiler_options.continue_compilation) return err;
        err_ = err;
        if (!err) object_files.push_back(tmp_o);
        file_objects.push_back(err ? "" : tmp_o);
    }
    if (object_files.size() == 0) {
        return err_;
    } else {
        if ((any_fortran_src || any_asr_src) && !found_main && !opts.shared_link
                && !has_foreign_native_file && err_ == 0
                && (backend == Backend::llvm || backend == Backend::c
                    || backend == Backend::cpp)) {
            std::cerr << "semantic error: no main program found; "
                "cannot build an executable. To compile this file as a "
                "library, use the `-c` option." << std::endl;
            return 1;
        }
        // The objects take the places of their input files among the
        // libraries and linker arguments
        std::vector<LCompilers::LinkInput> link_inputs;
        size_t file_index = 0;
        for (const LCompilers::LinkInput &input : opts.link_inputs) {
            if (input.kind != LCompilers::LinkInput::Kind::File) {
                link_inputs.push_back(input);
            } else if (file_index < file_objects.size()) {
                if (!file_objects[file_index].empty()) {
                    link_inputs.push_back({input.kind,
                        file_objects[file_index]});
                }
                file_index++;
            }
        }
        for (; file_index < file_objects.size(); file_index++) {
            if (!file_objects[file_index].empty()) {
                link_inputs.push_back({LCompilers::LinkInput::Kind::File,
                    file_objects[file_index]});
            }
        }
        int status_code = err_ + link_executable(link_inputs, outfile, compiler_options.time_report, runtime_library_dir,
                backend, opts.static_link, opts.shared_link, opts.linker, opts.linker_path, true,
                opts.arg_v, opts.emscripten_settings, compiler_options,
                opts.linker_crt, opts.sysroot);
        auto end_time = std::chrono::high_resolution_clock::now();
        if (compiler_options.time_report) {
            int64_t total_time = std::chrono::duration_cast<std::chrono::microseconds>(end_time - start_time).count();
            std::string message = "Total time: " + std::to_string(total_time / 1000) + "." + std::to_string(total_time % 1000) + " ms";
            compiler_options.po.vector_of_time_report.push_back(message);

            print_time_report(compiler_options.po.vector_of_time_report);
        }

        return status_code;
    }
}

int main(int argc, char *argv[])
{
    // Remove the intermediate files however main() returns, also after an
    // exception from main_app() is caught below
    struct RemoveTempDir {
        ~RemoveTempDir() { temp_dir.remove(); }
    } remove_temp_dir;
    // Say where they are kept when the process exits, also by exit(), as
    // the stacktrace printer of a crash does; the signal handlers say it
    // when a signal ends the process
    atexit([]() { temp_dir.report_kept(); });
    LCompilers::initialize();
#if defined(HAVE_LFORTRAN_STACKTRACE)
    LCompilers::print_stack_on_segfault();
#endif
    // After print_stack_on_segfault(), whose handlers a crash then reaches
    temp_dir.remove_on_signal();
    try {
        return main_app(argc, argv);
    } catch(const LCompilers::LCompilersException &e) {
        if (e.error_code() ==
                LFORTRAN_ASR_PASS_VERIFY_FAILED) {
            std::cerr << "ASR_FUZZ_FAILURE phase=pass "
                << e.msg() << std::endl;
            return 3;
        }
        std::cerr << "Internal Compiler Error: Unhandled exception" << std::endl;
        std::vector<LCompilers::StacktraceItem> d = e.stacktrace_addresses();
        get_local_addresses(d);
        get_local_info(d);
        std::cerr << stacktrace2str(d, LCompilers::stacktrace_depth);
        std::cerr << e.name() + ": " << e.msg() << std::endl;
        return 1;
    } catch(const LCompilers::TempDirError &e) {
        std::cerr << "error: " << e.what() << std::endl;
        return 1;
    } catch(const std::runtime_error &e) {
        std::cerr << "runtime_error: " << e.what() << std::endl;
        return 1;
    } catch(const std::exception &e) {
        std::cerr << "std::exception: " << e.what() << std::endl;
        return 1;
    } catch(...) {
        std::cerr << "Unknown Exception" << std::endl;
        return 1;
    }
    return 0;
}
