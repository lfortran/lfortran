#include "libasr/utils.h"
#include <libasr/temp_dir.h>
#include <cctype>
#include <chrono>
#include <iostream>
#include <stdio.h>
#include <stdlib.h>
#include <filesystem>
#include <map>
#include <set>
#include <random>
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
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/modfile.h>
#include <libasr/config.h>
#include <lfortran/fortran_kernel.h>
#include <libasr/string_utils.h>
#ifdef HAVE_LFORTRAN_LLVM
#include <llvm/Object/Archive.h>
#include <llvm/Object/Binary.h>
#include <llvm/Object/ObjectFile.h>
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
        compiler_options.c_preprocessor);
    std::cerr << diagnostics.render(lm, compiler_options);
    if (res.ok) {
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
    LCompilers::ASR::TranslationUnit_t* asr = r.result;

    Allocator al(64*1024*1024);
    compiler_options.po.always_run = true;
    compiler_options.po.run_fun = "f";

    // What was reported so far is printed already; a pass reports a hard
    // error by adding it, and then there is no ASR to print.
    diagnostics.diagnostics.clear();
    pass_manager.apply_passes(al, asr, compiler_options.po, diagnostics);
    if (diagnostics.has_error()) {
        std::cerr << diagnostics.render(lm, compiler_options);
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
        Allocator al(64*1024*1024);
        compiler_options.po.always_run = true;
        compiler_options.po.run_fun = "f";
        pass_manager.dump_all_passes(al, asr.result, compiler_options.po, diagnostics, lm);
        std::cerr << diagnostics.render(lm, compiler_options);

        if (compiler_options.gpu_backend == "metal") {
            LCompilers::diag::Diagnostics metal_diag;
            LCompilers::Result<std::string> metal_res =
                LCompilers::asr_to_metal(al, *asr.result, metal_diag, compiler_options);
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
                LCompilers::asr_to_cuda(al, *asr.result, cuda_diag, compiler_options);
            if (cuda_res.ok) {
                std::ofstream outfile("pass_cuda_codegen.cu");
                outfile << cuda_res.result << "\n";
                outfile.close();
            } else {
                std::cerr << cuda_diag.render(lm, compiler_options);
                std::cerr << "CUDA code generation failed.\n";
            }
        }
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }
    return 0;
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
            std::string modfile_binary = LCompilers::save_modfile(*tu, lm, omit_function_bodies);

            m->m_symtab->parent = orig_symtab;

            LCOMPILERS_ASSERT(LCompilers::asr_verify(u, true, diagnostics));

            std::string modfile_name;
            if (!m->m_parent_module) {
                modfile_name = std::string(m->m_name) + ".mod";
            } else {
                modfile_name = std::string(m->m_parent_module) + "@" + std::string(m->m_name) + ".smod";
            }

	    std::filesystem::path filename { modfile_name };
            std::filesystem::path fullpath = compiler_options.po.mod_files_dir / filename;
            {
                std::ofstream out;
		out.open(fullpath, std::ofstream::out | std::ofstream::binary);
                out << modfile_binary;
            }

            // Create an empty modfile for submodules using submodule name to satify CMAKE condition.
            if (m->m_parent_module) {
                std::filesystem::path emptyfile_filename { std::string(m->m_name) + ".mod" };
                std::filesystem::path emptyfile_fullpath = compiler_options.po.mod_files_dir / emptyfile_filename;
                {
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

// Which modules the object file of a source file compiled for an executable
// defines. Without separate compilation, the object of the main program
// defines the modules it uses, and the other objects define none: the
// procedures outside of modules and BLOCK DATA only refer to them.
struct ModuleObjectInfo {
    // The modules and submodules declared in the source file, each with the
    // module it belongs to (a submodule's root ancestor, a module itself)
    std::map<std::string, std::string> own;
    // The modules the object file defines
    std::set<std::string> defined;
    // The modules whose code or data the code of the object file refers to
    // without defining them
    std::set<std::string> referenced;
    // For each module the file declares, the other modules whose code or
    // data the module's own code refers to
    std::map<std::string, std::set<std::string>> needs;
};

// A Fortran source file compiled with the LLVM backend, with the index of its
// object file and the modules that object defines
struct SourceObject {
    std::string source;
    size_t object_index;
    ModuleObjectInfo modules;
};

#ifdef HAVE_LFORTRAN_LLVM

namespace module_references {

using namespace LCompilers;

// Collects the modules, other than `self`, whose code or data the walked code
// refers to. Only references count, not the symbols that a `use` makes
// accessible: a named constant is folded, an interface or a derived type
// generates nothing by itself, and a call of a generic procedure, an operator
// or a type-bound procedure names the specific procedure it calls.
class ModuleReferenceVisitor
    : public ASR::BaseWalkVisitor<ModuleReferenceVisitor> {
public:
    ModuleReferenceVisitor(const std::string &self,
            std::set<std::string> &referenced)
        : self(self), referenced(referenced) {}

    // An interface body generates no code
    void visit_Function(const ASR::Function_t &x) {
        if (ASRUtils::get_FunctionType(x)->m_deftype
                == ASR::deftypeType::Interface) {
            return;
        }
        BaseWalkVisitor::visit_Function(x);
    }

    void visit_Variable(const ASR::Variable_t &x) {
        if (x.m_type_declaration) {
            refer_to_type(x.m_type_declaration,
                ASRUtils::is_class_type(x.m_type));
        }
        BaseWalkVisitor::visit_Variable(x);
    }

    void visit_Namelist(const ASR::Namelist_t &x) {
        for (size_t i = 0; i < x.n_var_list; i++) {
            refer_to(x.m_var_list[i]);
        }
    }

    // The procedures a type the code defines binds are in its vtable
    void visit_StructMethodDeclaration(const ASR::StructMethodDeclaration_t &x) {
        refer_to(x.m_proc);
    }

    void visit_Var(const ASR::Var_t &x) {
        refer_to(x.m_v);
    }

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        refer_to(x.m_name);
        BaseWalkVisitor::visit_FunctionCall(x);
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        refer_to(x.m_name);
        BaseWalkVisitor::visit_SubroutineCall(x);
    }

    void visit_StructConstructor(const ASR::StructConstructor_t &x) {
        refer_to_type(x.m_dt_sym, false);
        BaseWalkVisitor::visit_StructConstructor(x);
    }

    void visit_StructConstant(const ASR::StructConstant_t &x) {
        refer_to_type(x.m_dt_sym, false);
        BaseWalkVisitor::visit_StructConstant(x);
    }

    void visit_alloc_arg(const ASR::alloc_arg_t &x) {
        if (x.m_sym_subclass) refer_to_type(x.m_sym_subclass, true);
        BaseWalkVisitor::visit_alloc_arg(x);
    }

    void visit_TypeStmtName(const ASR::TypeStmtName_t &x) {
        refer_to_type(x.m_sym, true);
        BaseWalkVisitor::visit_TypeStmtName(x);
    }

    void visit_ClassStmt(const ASR::ClassStmt_t &x) {
        refer_to_type(x.m_sym, true);
        BaseWalkVisitor::visit_ClassStmt(x);
    }

    void visit_FileRead(const ASR::FileRead_t &x) {
        if (x.m_nml) refer_to(x.m_nml);
        BaseWalkVisitor::visit_FileRead(x);
    }

    void visit_FileWrite(const ASR::FileWrite_t &x) {
        if (x.m_nml) refer_to(x.m_nml);
        BaseWalkVisitor::visit_FileWrite(x);
    }

    void visit_dtio_binding(const ASR::dtio_binding_t &x) {
        refer_to(x.m_procedure);
        if (x.m_callback) refer_to(x.m_callback);
        BaseWalkVisitor::visit_dtio_binding(x);
    }

private:
    std::string self;
    std::set<std::string> &referenced;
    std::set<std::pair<ASR::symbol_t*, bool>> seen_types;

    // A variable, a procedure or a procedure pointer of a module needs the
    // module's code or data, unless it is a named constant or an interface
    // that no module procedure implements
    void refer_to(ASR::symbol_t *sym) {
        sym = ASRUtils::symbol_get_past_external(sym);
        if (sym == nullptr) return;
        switch (sym->type) {
            case ASR::symbolType::StructMethodDeclaration: {
                refer_to(ASR::down_cast<ASR::StructMethodDeclaration_t>(sym)->m_proc);
                return;
            }
            case ASR::symbolType::Namelist: {
                visit_Namelist(*ASR::down_cast<ASR::Namelist_t>(sym));
                return;
            }
            case ASR::symbolType::Variable: {
                // A component is part of the derived-type object it is
                // accessed through
                ASR::asr_t *owner = ASRUtils::symbol_parent_symtab(sym)->asr_owner;
                if (ASR::down_cast<ASR::Variable_t>(sym)->m_storage
                            == ASR::storage_typeType::Parameter
                        || (owner && ASR::is_a<ASR::symbol_t>(*owner)
                            && ASR::is_a<ASR::Struct_t>(
                                *ASR::down_cast<ASR::symbol_t>(owner)))) {
                    return;
                }
                break;
            }
            case ASR::symbolType::Function: {
                ASR::FunctionType_t *type = ASRUtils::get_FunctionType(
                    ASR::down_cast<ASR::Function_t>(sym));
                if (type->m_deftype == ASR::deftypeType::Interface
                        && !type->m_module) {
                    return;
                }
                break;
            }
            default: {
                return;
            }
        }
        ASR::Module_t *m = ASRUtils::get_sym_module(sym);
        if (m && self != m->m_name
                && !ASRUtils::is_header_only_runtime_module(*m)) {
            referenced.insert(m->m_name);
        }
    }

    // An object of a derived type refers to its finalizers and to the default
    // targets of its procedure-pointer components, also through its parent
    // type and the types of its components; a polymorphic one also refers to
    // the type-bound procedures in its vtable
    void refer_to_type(ASR::symbol_t *sym, bool polymorphic) {
        sym = ASRUtils::symbol_get_past_external(sym);
        if (sym == nullptr || !ASR::is_a<ASR::Struct_t>(*sym)
                || !seen_types.insert({sym, polymorphic}).second) {
            return;
        }
        ASR::Struct_t *t = ASR::down_cast<ASR::Struct_t>(sym);
        SymbolTable *scope = ASRUtils::symbol_parent_symtab(sym);
        for (size_t i = 0; i < t->n_member_functions; i++) {
            ASR::symbol_t *final_proc
                = scope->resolve_symbol(t->m_member_functions[i]);
            if (final_proc) refer_to(final_proc);
        }
        if (t->m_parent) refer_to_type(t->m_parent, polymorphic);
        for (auto &item : t->m_symtab->get_scope()) {
            if (polymorphic
                    && ASR::is_a<ASR::StructMethodDeclaration_t>(*item.second)) {
                refer_to(item.second);
            }
            if (!ASR::is_a<ASR::Variable_t>(*item.second)) continue;
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(item.second);
            if (v->m_symbolic_value) visit_expr(*v->m_symbolic_value);
            if (v->m_type_declaration) {
                refer_to_type(v->m_type_declaration, false);
            }
        }
    }
};

} // namespace module_references

// Called before the modules the object file does not define are marked as
// external; with `refers_to_modules`, the procedures outside of modules and
// BLOCK DATA are compiled and refer to the modules their code uses
static void collect_module_object_info(
        const LCompilers::ASR::TranslationUnit_t &asr, bool defines_modules,
        bool refers_to_modules, ModuleObjectInfo &info)
{
    using namespace LCompilers;
    using module_references::ModuleReferenceVisitor;
    for (auto &item : asr.m_symtab->get_scope()) {
        if (ASR::is_a<ASR::Function_t>(*item.second)
                || ASR::is_a<ASR::BlockData_t>(*item.second)) {
            if (!defines_modules && refers_to_modules) {
                ModuleReferenceVisitor v("", info.referenced);
                v.visit_symbol(*item.second);
            }
            continue;
        }
        if (!ASR::is_a<ASR::Module_t>(*item.second)) continue;
        ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(item.second);
        if (ASRUtils::is_header_only_runtime_module(*m)) continue;
        if (!m->m_loaded_from_mod) {
            ASR::Module_t *root = m;
            while (root->m_parent_module) {
                ASR::symbol_t *parent
                    = asr.m_symtab->get_symbol(root->m_parent_module);
                if (!parent || !ASR::is_a<ASR::Module_t>(*parent)) break;
                root = ASR::down_cast<ASR::Module_t>(parent);
            }
            info.own[m->m_name] = root->m_name;
            ModuleReferenceVisitor v(m->m_name, info.needs[m->m_name]);
            v.visit_symbol(*item.second);
        }
        if (defines_modules) {
            info.defined.insert(m->m_name);
        }
    }
}

// For each source object, the modules declared in its file that its object
// file must define as well: those whose code or data some object refers to
// but no object defines, with their submodules, and then, until nothing
// changes, those that the code of a module defined this way refers to.
static std::vector<std::set<std::string>> modules_to_define(
        const std::vector<SourceObject> &source_objects)
{
    std::set<std::string> defined;
    for (const auto &so : source_objects) {
        defined.insert(so.modules.defined.begin(), so.modules.defined.end());
    }
    std::set<std::string> undefined;
    for (const auto &so : source_objects) {
        for (const auto &name : so.modules.referenced) {
            if (defined.find(name) == defined.end()) undefined.insert(name);
        }
    }
    std::vector<std::set<std::string>> to_define(source_objects.size());
    bool changed = !undefined.empty();
    while (changed) {
        changed = false;
        for (size_t i = 0; i < source_objects.size(); i++) {
            const ModuleObjectInfo &modules = source_objects[i].modules;
            for (const auto &own : modules.own) {
                if ((undefined.find(own.first) == undefined.end()
                        && undefined.find(own.second) == undefined.end())
                        || !to_define[i].insert(own.first).second) {
                    continue;
                }
                changed = true;
                for (const auto &name : modules.needs.at(own.first)) {
                    if (defined.find(name) == defined.end()) {
                        undefined.insert(name);
                    }
                }
            }
        }
    }
    return to_define;
}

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

// `module_info` receives the modules the file declares, those its object
// file defines, and those whose code or data its code or a declared module
// refers to; with `define_modules`, the object file defines the modules it
// names (and no others) and the file is compiled again, so its .mod files are
// not written and only its errors are reported.
int compile_src_to_object_file(const std::string &infile,
        const std::string &outfile,
        bool time_report,
        bool assembly,
        CompilerOptions &compiler_options,
        LCompilers::PassManager& lpm,
        bool arg_c,
        bool *found_main,
        bool from_asr=false,
        ModuleObjectInfo *module_info=nullptr,
        const std::set<std::string> *define_modules=nullptr)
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
    if (compiler_options.generate_code_for_global_procedures) {
        compiler_options.po.intrinsic_symbols_mangling = true;
        compiler_options.po.intrinsic_module_name_mangling = true;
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
    if (define_modules == nullptr || diagnostics.has_error()) {
        std::cerr << diagnostics.render(lm, compiler_options);
    }
    // With --continue-compilation, the ASR is returned despite errors; no
    // .mod or object file may be written from it.
    if (result.ok && !diagnostics.has_error()) {
        asr = result.result;
    } else {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return 1;
    }

    // Save .mod files generated from Fortran source.
    if (!from_asr && define_modules == nullptr) {
        t1 = std::chrono::high_resolution_clock::now();
        int err = save_mod_files(*asr, compiler_options, lm);
        t2 = std::chrono::high_resolution_clock::now();
        time_save_mod = std::chrono::duration_cast<std::chrono::microseconds>(t2 - t1).count();
        if (err) return err;
    }

    if (define_modules == nullptr
        && !(compiler_options.separate_compilation || compiler_options.generate_code_for_global_procedures)
        && !LCompilers::ASRUtils::main_program_present(*asr)
        && !LCompilers::ASRUtils::global_function_present(*asr)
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
        if (module_info) {
            collect_module_object_info(*asr, false, false, *module_info);
        }
        LCompilers::LLVMEvaluator e(compiler_options);
        e.create_empty_object_file(outfile);
        return 0;
    }
    if (found_main && LCompilers::ASRUtils::main_program_present(*asr)) {
        *found_main = true;
    }

    // if compiler_options.generate_code_for_global_procedures is true, then mark all modules as external
    // so that they are not compiled again; the same holds for the modules
    // that a BLOCK DATA program unit uses
    bool modules_external = !LCompilers::ASRUtils::main_program_present(*asr) && arg_c
            && (compiler_options.generate_code_for_global_procedures
                || LCompilers::ASRUtils::block_data_present(*asr))
            && !compiler_options.separate_compilation;
    if (module_info) {
        collect_module_object_info(*asr, !modules_external, true, *module_info);
    }
    if (define_modules != nullptr) {
        LCompilers::ASRUtils::mark_modules_as_external(*asr, *define_modules);
    } else if (modules_external) {
        LCompilers::ASRUtils::mark_modules_as_external(*asr);
    }

    diagnostics.diagnostics.clear();
    LCompilers::ASRObjectResult pipeline_result =
        LCompilers::compile_asr_to_object(
            *asr, infile, outfile, assembly, compiler_options, lpm,
            fe, lm, diagnostics);
    if (define_modules == nullptr || diagnostics.has_error()) {
        std::cerr << diagnostics.render(lm, compiler_options);
    }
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
        std::string cppfile = temp_dir.file(
            std::filesystem::path(outfile).filename().string() + ".cpp");
        {
            std::ofstream out;
            out.open(cppfile);
            out << src;
        }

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
        std::string cmd = CXX + " " + options + " -o " + quote_path(outfile)
            + " -c " + quote_path(cppfile);
        if (verbose) {
            std::cout << cmd << std::endl;
        }
        int err = system(cmd.c_str());
        if (err) {
            std::cout << "The command '" + cmd + "' failed." << std::endl;
            return 11;
        }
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
        std::string cfile = temp_dir.file(
            std::filesystem::path(outfile).filename().string() + ".c");
        {
            std::ofstream out;
            out.open(cfile);
            out << src;
        }

        std::string CC = get_c_compiler("gcc");
        std::string options = " -I" + rtlib_header_dir
            + relocation_model_flag(compiler_options.relocation_model);
        std::string cmd = CC + " " + options + " -o " + quote_path(outfile)
            + " -c " + quote_path(cfile);
        if (verbose) {
            std::cout << cmd << std::endl;
        }
        int err = system(cmd.c_str());
        if (err) {
            std::cout << "The command '" + cmd + "' failed." << std::endl;
            return 11;
        }
    }

    return 0;
}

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
    std::cerr << diagnostics.render(lm, compiler_options);
    if (!res.ok) {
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
        std::cerr << "`--march`, `--mcpu`, and `--mtune` require an LLVM-based backend"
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
        std::cerr << "`--mcmodel` requires the LLVM backend to be enabled. Recompile with `WITH_LLVM=yes`."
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

    lcompilers_unique_ID_separate_compilation = ( parser.opts.compiler_options.separate_compilation || compiler_options.generate_code_for_global_procedures ) ? LCOMPILERS_UNIQUE_ID : "";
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


    if (CLI::NonexistentPath(opts.arg_file).empty()) {
        std::cerr << "error: no such file or directory: '" + opts.arg_file + "'" << std::endl;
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
        dump_all_passes(opts.arg_file, compiler_options, lfortran_pass_manager);
    }

    if (opts.arg_E) {
        return emit_c_preprocessor(opts.arg_file, compiler_options);
    }

    if (opts.show_prescan) {
        return emit_prescan(opts.arg_file, compiler_options);
    }
    if (opts.show_tokens) {
        return emit_tokens(opts.arg_file, false, compiler_options);
    }
    if (opts.show_ast) {
        return emit_ast(opts.arg_file, compiler_options);
    }
    if (opts.show_ast_f90) {
        return emit_ast_f90(opts.arg_file, compiler_options);
    }
    lfortran_pass_manager.parse_pass_arg(opts.arg_pass, opts.skip_pass);
    if (compiler_options.rename_symbol) {
        return LCompilers::get_all_occurences(opts.arg_file, compiler_options);
    }
    if (compiler_options.lookup_name) {
        return get_definitions(opts.arg_file, compiler_options);
    }
    if ( compiler_options.semantics_only ) {
        return run_parser_and_semantics(opts.arg_file, compiler_options);
    }
    if (opts.verify_asr) {
        return verify_asr_input(opts.arg_file, compiler_options);
    }
    if (opts.show_asr) {
        return emit_asr(opts.arg_file, lfortran_pass_manager,
                compiler_options, opts.from_asr);
    }
    if (opts.show_document_symbols) {
        return get_symbols(opts.arg_file, compiler_options);
    }

    if (opts.show_errors) {
        return get_errors(opts.arg_file, compiler_options);
    }
    lfortran_pass_manager.use_default_passes();
    if (opts.show_llvm) {
#ifdef HAVE_LFORTRAN_LLVM
        return emit_llvm(opts.arg_file, lfortran_pass_manager,
                            compiler_options, opts.from_asr);
#else
        std::cerr << "The --show-llvm option requires the LLVM backend to be enabled. Recompile with `WITH_LLVM=yes`." << std::endl;
        return 1;
#endif
    }
    if (opts.show_mlir || opts.show_llvm_from_mlir) {
#ifdef HAVE_LFORTRAN_MLIR
        return handle_mlir(opts.arg_file, outfile, compiler_options,
            opts.show_mlir, opts.show_llvm_from_mlir);
#else
        std::cerr << "The `--show-mlir` option requires the MLIR backend to be "
            "enabled. Recompile with `WITH_MLIR=yes`." << std::endl;
        return 1;
#endif
    }
    if (opts.show_asm) {
#ifdef HAVE_LFORTRAN_LLVM
        return emit_asm(opts.arg_file, lfortran_pass_manager,
                        compiler_options);
#else
        std::cerr << "The --show-asm option requires the LLVM backend to be enabled. Recompile with `WITH_LLVM=yes`." << std::endl;
        return 1;
#endif
    }
    if (opts.show_wat) {
        return emit_wat(opts.arg_file, compiler_options);
    }
    if (opts.show_cpp) {
        return emit_cpp(opts.arg_file, compiler_options);
    }
    if (opts.show_c) {
        return emit_c(opts.arg_file, lfortran_pass_manager, compiler_options);
    }
    if (opts.show_julia) {
        return emit_julia(opts.arg_file, compiler_options);
    }
    if (opts.show_lean) {
        return emit_lean(opts.arg_file, compiler_options);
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
        return emit_gpu_kernel_source(opts.arg_file, lfortran_pass_manager,
            compiler_options);
    }
    if (opts.show_fortran) {
        return emit_fortran(opts.arg_file, lfortran_pass_manager, compiler_options);
    }
    if (opts.arg_S) {
        if (backend == Backend::llvm) {
#ifdef HAVE_LFORTRAN_LLVM
            int result = compile_to_assembly_file(opts.arg_file, outfile,
                compiler_options.time_report, compiler_options,
                lfortran_pass_manager, opts.from_asr);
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
        int result;
        if (backend == Backend::llvm) {
#ifdef HAVE_LFORTRAN_LLVM
            result = compile_src_to_object_file(opts.arg_file, outfile, compiler_options.time_report, false,
                compiler_options, lfortran_pass_manager, opts.arg_c, nullptr,
                opts.from_asr);
#else
            std::cerr << "The -c option requires the LLVM backend to be enabled. Recompile with `WITH_LLVM=yes`." << std::endl;
            return 1;
#endif
        } else if (backend == Backend::c) {
            result = compile_to_object_file_c(opts.arg_file, outfile, opts.arg_v, false,
                    rtlib_c_header_dir, lfortran_pass_manager, compiler_options, opts.arg_c, nullptr);
        } else if (backend == Backend::cpp) {
            result = compile_to_object_file_cpp(opts.arg_file, outfile, opts.arg_v, false,
                    true, rtlib_c_header_dir, compiler_options, opts.arg_c, nullptr);
        } else if (backend == Backend::x86) {
            result = compile_to_binary_x86(opts.arg_file, outfile, compiler_options.time_report, compiler_options);
        } else if (backend == Backend::wasm) {
            result = compile_to_binary_wasm(opts.arg_file, outfile, compiler_options.time_report, compiler_options);
        } else if (backend == Backend::fortran) {
            result = compile_to_binary_fortran(opts.arg_file, outfile, compiler_options, lfortran_pass_manager);
        } else if (backend == Backend::mlir) {
#ifdef HAVE_LFORTRAN_MLIR
            result = handle_mlir(opts.arg_file, outfile, compiler_options, false, false);
#else
            std::cerr << "The -c option with `--backend=mlir` requires the "
                "MLIR backend to be enabled. Recompile with `WITH_MLIR=yes`."
                << std::endl;
            return 1;
#endif
        } else {
            throw LCompilers::LCompilersException("Unsupported backend.");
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
    // The Fortran source files compiled with the LLVM backend
    std::vector<SourceObject> source_objects;
    for (const auto &arg_file : opts.arg_files) {
        int err = 0;
        ModuleObjectInfo module_info;
        bool collected_module_info = false;
        // The object of a source file goes to the temporary directory, which
        // is removed with it after the link
        auto temp_object_file = [&]() {
            return temp_dir.file(std::filesystem::path(arg_file).filename()
                .replace_extension(".o").string());
        };
        std::string tmp_o;
        if (opts.from_asr && arg_file == opts.arg_file) {
            any_asr_src = true;
            tmp_o = temp_object_file();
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
        } else if (endswith(arg_file, ".f90") || endswith(arg_file, ".f") ||
            endswith(arg_file, ".F90") || endswith(arg_file, ".F")) {
            any_fortran_src = true;
            if (backend == Backend::x86) {
                return compile_to_binary_x86(arg_file, outfile,
                        compiler_options.time_report, compiler_options);
            }
            if (backend != Backend::wasm) {
                tmp_o = temp_object_file();
            }
            if (backend == Backend::llvm) {
#ifdef HAVE_LFORTRAN_LLVM
                err = compile_src_to_object_file(arg_file, tmp_o, compiler_options.time_report, false,
                    compiler_options, lfortran_pass_manager, true, &found_main,
                    false, &module_info);
                collected_module_info = true;
#else
                std::cerr << "Compiling Fortran files to object files requires the LLVM backend to be enabled. Recompile with `WITH_LLVM=yes`." << std::endl;
                return 1;
#endif
            } else if (backend == Backend::cpp) {
                err = compile_to_object_file_cpp(arg_file, tmp_o, opts.arg_v, false,
                        true, rtlib_c_header_dir, compiler_options, true, &found_main);
            } else if (backend == Backend::c) {
                err = compile_to_object_file_c(arg_file, tmp_o, opts.arg_v,
                        false, rtlib_c_header_dir, lfortran_pass_manager, compiler_options, true, &found_main);
            } else if (backend == Backend::fortran) {
                err = compile_to_binary_fortran(arg_file, tmp_o, compiler_options, lfortran_pass_manager);
            } else if (backend == Backend::wasm) {
                err = compile_to_binary_wasm(arg_file, outfile,
                        compiler_options.time_report, compiler_options);
            } else if (backend == Backend::mlir) {
#ifdef HAVE_LFORTRAN_MLIR
                err = handle_mlir(arg_file, tmp_o, compiler_options, false, false);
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
            tmp_o = temp_object_file();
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
        if (!err) {
            if (collected_module_info) {
                source_objects.push_back({arg_file, object_files.size(),
                    module_info});
            }
            object_files.push_back(tmp_o);
        }
        file_objects.push_back(err ? "" : tmp_o);
    }
#ifdef HAVE_LFORTRAN_LLVM
    if (err_ == 0 && found_main && !compiler_options.separate_compilation) {
        // A module whose code or data procedures outside of the main program
        // refer to, but that the object of the main program does not define
        // (because the main program does not use it), is defined by the
        // object of its own source file, compiled again for it; so are its
        // submodules and the modules their code refers to.
        std::vector<std::set<std::string>> to_define
            = modules_to_define(source_objects);
        // Compiling a file again is left out of the time report
        bool time_report = compiler_options.time_report;
        compiler_options.time_report = false;
        compiler_options.po.time_report = false;
        for (size_t i = 0; i < source_objects.size(); i++) {
            if (to_define[i].empty()) continue;
            const SourceObject &so = source_objects[i];
            int err = compile_src_to_object_file(so.source,
                object_files[so.object_index], false,
                false, compiler_options, lfortran_pass_manager, true, nullptr,
                false, nullptr, &to_define[i]);
            if (err) return err;
        }
        compiler_options.time_report = time_report;
        compiler_options.po.time_report = time_report;
    }
#endif
    if (object_files.size() == 0) {
        return err_;
    } else {
        if ((any_fortran_src || any_asr_src) && !found_main && err_ == 0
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
