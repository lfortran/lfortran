# NAME

LFortran - modern interactive LLVM-based Fortran compiler

# SYNOPSIS

lfortran [OPTIONS] [files...] [SUBCOMMAND]

# DESCRIPTION

LFortran is a modern interactive Fortran compiler based on LLVM.

# OPTIONS

- `-h, --help`: Print this help message and exit
- `--help=warnings`: Print the warnings, their groups and defaults, and the precedence of the warning options, and exit
- `-S`: Emit assembly, do not assemble or link
- `-c`: Compile and assemble, do not link
- `-o TEXT`: Specify the file to place the compiler's output into
- `-v`: Be more verbose
- `-E`: Preprocess only; do not compile, assemble, or link
- `-l TEXT ...`: Link library option
- `-L TEXT ...`: Library path option
- `-I TEXT ...`: Include path
- `-J TEXT`: Where to save mod files
- `-g`: Compile with debugging information
- `-D TEXT ...`: Define `<macro>=<value>` (or 1 if `<value>` omitted)
- `-U TEXT ...`: Undefine `<macro>`, including a predefined one; `-D` and `-U` options apply in command line order
- `--version`: Display compiler version information
- `--linker-arg=ARG`: Pass `ARG` to the linker, in command line order with the files, `-L` and `-l`; repeat it for each argument, for example `--linker-arg=-rpath --linker-arg=/opt/lib`
- `--pic`: Generate position independent code, as for a shared library
- `--pie`: Generate position independent code for an executable. It does not select a position independent executable link; use `--linker-arg=-pie` for that
- `--default-integer-kind=KIND`: Kind of the default integer type (`4` or `8`); kind 8 also selects `--descriptor-index-64`
- `--default-real-kind=KIND`: Kind of the default real type (`4` or `8`); double precision stays kind 8
- `--fixed-line-length=N`: Ignore text after column `N` (at least 7, default 72) of fixed-form lines; `none` (or `0`) uses the whole line. It does not select fixed form
- `--cpp`: Enable C preprocessing (`--no-cpp` disables it)
- `--fixed-form`: Use fixed form Fortran source parsing
- `--fixed-form-infer`: Use heuristics to infer if a file is in fixed form
- `--prescan`: Prescan source before parsing (default: on; `--no-prescan` disables it)
- `--show-prescan`: Show the source code after prescanning (and after C preprocessing with `--cpp`) and exit
- `--show-tokens`: Show tokens for the given file and exit
- `--show-ast`: Show AST for the given file and exit
- `--show-asr`: Show ASR for the given file and exit
- `--intrinsic-mods`: Show intrinsic modules in ASR
- `--show-ast-f90`: Show Fortran from AST for the given file and exit
- `--color=WHEN`: Color diagnostics and AST/ASR: `auto` (the default) colors
  only output to a terminal and not when the `NO_COLOR` environment variable
  is set to a non-empty value, `always` or `never`
- `--indent`: Indent printed AST/ASR (default: on; `--no-indent` disables it)
- `--tree`: Tree structure print ASR/AST
- `--json`: Print ASR/AST Json format
- `--clojure`: Print lossless ASR in canonical Clojure/EDN format
- `--member-names`: Include ASR member names in Clojure/EDN output (default: on; `--no-member-names` omits them)
- `--from-asr`: Parse the input file as ASR text
- `--verify-asr`: Parse and verify standalone ASR text without running passes
- `--verify-passes`: Verify ASR after every pass
- `--loc`: Include location information in ASR/AST JSON format (default: on; `--no-loc` skips it)
- `--visualize`: Print ASR/AST Visualization
- `--pass TEXT`: Apply the ASR pass and show ASR (implies --show-asr)
- `--skip-pass TEXT`: Skip an ASR pass in the default pipeline
- `--show-llvm`: Show LLVM IR for the given file and exit
- `--show-cpp`: Show C++ translation source for the given file and exit
- `--show-c`: Show C translation source for the given file and exit
- `--show-asm`: Show assembly for the given file and exit
- `--show-wat`: Show WAT (WebAssembly Text Format) and exit
- `--show-julia`: Show Julia translation source for the given file and exit
- `--show-lean`: Show Lean 4 translation source for the given file and exit (prototype)
- `--show-gpu-kernel`: Show the GPU kernel source for the backend selected by `--gpu` and exit
- `--gpu-cpu-fallback`: Run a parallel loop that uses a construct the selected GPU does not support (`real(8)` on Metal, `real(10)` or `real(16)`, or input/output) on the CPU with a warning, instead of failing compilation. A loop the GPU offloading pipeline cannot lower is still an error
- `--show-fortran`: Show Fortran translation source for the given file and exit
- `--show-stacktrace`: Show internal stacktrace on compiler errors
- `--symtab-only`: Only create symbol tables in ASR (skip executable stmt)
- `--time-report`: Show compilation time report
- `--save-temps`: Keep the temporary directory of the intermediate files and print its path
- `--clean-temps`: Remove the temporary directories of compiler runs that were killed (whose process no longer exists) on this host and exit
- `--static`: Create a static executable
- `--warnings[=SELECTOR]`: Report the selected warning or group of warnings (see `--help=warnings`); without `SELECTOR`, restore the default warnings
- `--no-warnings[=SELECTOR]`: Do not report the selected warning or group; without `SELECTOR`, turn off all warnings
- `--warnings-as-errors[=SELECTOR]`: Make the selected reported warnings errors; without `SELECTOR`, all of them
- `--no-warnings-as-errors[=SELECTOR]`: Keep the selected reported warnings warnings; without `SELECTOR`, all of them. A warning name takes precedence over a group, and a group over the global options; among options of the same precedence, the last one wins
- `--style-warnings`: Report style warnings (default: on; `--no-style-warnings` disables them)
- `--error-banner`: Show error banner (default: on; `--no-error-banner` disables it)
- `--keep-going`: Collect error messages and continue compilation after encountering semantic errors
- `--error-format TEXT=human`: Control how errors are produced (human, short)
- `--backend TEXT=llvm`: Select a backend (llvm, c, cpp, x86, wasm, fortran, mlir, lean)
- `--gpu-compiler TEXT=nvcc`: Toolchain driver used to compile and link GPU device code
- `--openmp`: Enable OpenMP
- `--separate-compilation`: Generate object code into .o files
- `--rtlib`: Include the full runtime library in the LLVM output
- `--fast`: Recommended release mode; optimize for best performance on the host CPU (disable strict standard compliance; alias: `-Ofast`). Runs LLVM `-O3` plus ASR fast passes, disables bounds checking (`--bounds-check` to enable), enables fast-math (`--no-fast-math` to disable), and implies `--cpu=native`.
- `--fast-safe`: Optimizations of `--fast`, with runtime checks on. Cannot be combined with `--fast` or `-Ofast`
- `--fast-math`: Allow fast-math optimizations under `--fast` (default: on; `--no-fast-math` preserves NaN/Inf semantics)
- `--bounds-check`: Check array bounds at runtime (default: on; `--no-bounds-check` disables it; `--strict-bounds-check` requires exact sizes in calls)
- `-O<level>`: Optimization level: `0` (default), `1`, `2`, `3`, `s` (size), or `fast` (alias for `--fast`). Accepted mainly for compatibility with build tools; prefer `--fast` for release builds. Levels `1`, `2`, `3`, and `s` wire directly to LLVM optimization levels while keeping runtime bounds checking on (`--no-bounds-check` to disable), preserving IEEE floating-point semantics (no fast-math), and targeting a portable CPU (no `--cpu=native`).
- `--linker TEXT`: Linker for the LLVM backend. The default on Linux and macOS is the built-in LLD. An MLIR build keeps the external driver. `clang` and `gcc` select an external compiler driver
- `--linker-path TEXT`: Directory of an external linker
- `--target TEXT`: Generate code for the given target
- `--arch TEXT`: Generate code for the selected instruction-set architecture (`native` for the host)
- `--cpu TEXT`: Generate and tune code for the selected CPU (`native` for the host); `--arch` and `--tune` override its parts
- `--tune TEXT`: Tune code for the selected CPU without changing the instruction set (`native` for the host)
- `--code-model TEXT`: Select the LLVM code model (`tiny`, `small`, `kernel`, `medium`, `large`); every value given is validated, and the last one is used
- `--show-targets`: Show the registered targets
- `--show-c-include-dir`: Show the directory containing `ISO_Fortran_binding.h`
- `--implicit-typing`: Allow implicit typing (`--no-implicit-typing` disables it)
- `--implicit-interface`: Allow implicit interface
- `--implicit-arg-cast`: Allow implicit argument casting (`--no-implicit-arg-cast` disables it)
- `--logical-cast`: Allow implicit logical casting
- `--leading-space`: Print leading white space if format is unspecified
- `--interactive-parse`: Use interactive parse
- `--verbose`: Print debugging statements
- `--dump-passes`: Apply all the passes and dump the ASR into files
- `--dump-passes-f90`: Apply all passes and dump the ASR after each pass into Fortran files
- `--cumulative`: Apply all the passes cumulatively till the given pass
- `--max-proc-thunks INT`: Maximum active internal procedure thunks (default: 8)
- `--realloc-lhs`: Reallocate left hand side automatically on assignment (`--no-realloc-lhs` disables it)
- `--mangle=LIST`: Comma-separated symbol mangling options (`mod`, `intrinsic-mod`, `global`, `intrinsic`, `bindc`, `fortran`, `underscore`, `underscore-ext`, `all`)
- `--legacy-array-sections`: Enables passing array items as sections if required, and lets the elements of a dummy array whose last dimension is `1`, as in `a(lda, 1)`, be referenced past that dimension, as for an assumed-size `a(lda, *)`
- `--ignore-pragma`: Ignores all the pragmas
- `--stack-arrays`: Allocate automatic arrays on the stack, including eligible
  private numeric function-result temporaries and numeric elementwise-expression
  temporaries passed to `CALL` statements. Temporary bounds are evaluated at
  the original statement, and their storage is reclaimed at statement exit.
  User-declared allocatables and allocatable or pointer function results retain
  their allocation semantics.

# DEPRECATED OPTIONS

These temporary spellings still work for now and will be removed; see the
migration notes in the user guide (https://docs.lfortran.org/en/usage/).
All of them belong to the `deprecated-option` warning. Use
`--no-warnings=deprecated-option` to suppress them,
`--warnings=deprecated-option` to report the quiet ones as well, and
`--warnings-as-errors=deprecated-option` to make reported ones errors.

Warn by default:

- `--march=VALUE`, `--mcpu=VALUE`, `--mtune=VALUE`: use `--arch=VALUE`, `--cpu=VALUE`, `--tune=VALUE`
- `--disable-implicit-argument-casting`: use `--no-implicit-arg-cast`
- `--disable-realloc-lhs-arrays`: use `--no-realloc-lhs`
- `-fdefault-real-8`: use `--default-real-kind=8`
- `-fdefault-double-8`: omit it; double precision already stays kind 8
- `--generate-object-code`: use `--separate-compilation`
- `--dump-all-passes`, `--dump-all-passes-fortran`: use `--dump-passes`, `--dump-passes-f90`
- `--clean-temp`: use `--clean-temps`
- `--module-mangling`, `--intrinsic-module-mangling`, `--global-mangling`, `--intrinsic-mangling`, `--all-mangling`, `--bindc-mangling`, `--apply-fortran-mangling`: use `--mangle=LIST`

Quiet by default (reported with `--warnings=deprecated-option`, `--warnings=extra`, or `--warnings=all`):

- `-fPIC`, `-fPIE`: use `--pic`, `--pie`
- `-Wl,ARG1,ARG2`: use `--linker-arg=ARG1 --linker-arg=ARG2`
- `-fdefault-integer-8`: use `--default-integer-kind=8`
- `--disable-implicit-typing`: use `--no-implicit-typing`
- `--no-color`: use `--color=never`
- `--array-bounds-checking`, `--no-array-bounds-checking`: use `--bounds-check`, `--no-bounds-check`
- `--strict-array-bounds-checking`: use `--strict-bounds-check`
- `--realloc-lhs-arrays`, `--no-realloc-lhs-arrays`: use `--realloc-lhs`, `--no-realloc-lhs`
- `--implicit-argument-casting`, `--no-implicit-argument-casting`: use `--implicit-arg-cast`, `--no-implicit-arg-cast`
- `--logical-casting`: use `--logical-cast`
- `--style-suggestions`, `--no-style-suggestions`: use `--style-warnings`, `--no-style-warnings`
- `--print-targets`, `--print-c-include-dir`: use `--show-targets`, `--show-c-include-dir`
- `--show-gpu-kernel-source`: use `--show-gpu-kernel`
- `--verify-all-passes`: use `--verify-passes`
- `--with-intrinsic-mods`: use `--intrinsic-mods`
- `--print-leading-space`: use `--leading-space`
- `--continue-compilation`: use `--keep-going`
- `--internal-procedure-thunks=N`: use `--max-proc-thunks=N`
- `--device-compiler=CMD`: use `--gpu-compiler=CMD`
- `--gpu-allow-cpu-fallback`: use `--gpu-cpu-fallback`
- `--gpu-loop-transforms=LIST`, `--gpu-split-min-iterations=N`: use `--gpu-loop-opts=LIST`, `--gpu-split-min=N`
- `--mangle-underscore`, `--mangle-underscore-external`: use `--mangle=underscore`, `--mangle=underscore-ext`

# ENVIRONMENT

- `TMPDIR`: Directory for the private temporary directory
  `lfortran-<host>-<pid>-XXXXXX` of the intermediate files of an invocation
  (default `/tmp`). The directory is removed when the compiler finishes or
  fails, and when it is ended by a signal that it can catch (an interrupt such
  as `SIGINT`, `SIGQUIT`, `SIGTERM` or `SIGHUP`, a crash, or `SIGXCPU` or
  `SIGXFSZ`), unless `--save-temps` is given. After `SIGKILL` or a power loss,
  `--clean-temps` removes it.

# SUBCOMMANDS

- `fmt`: Format Fortran source files.
- `kernel`: Run in Jupyter kernel mode.
- `mod`: Fortran mod file utilities.
- `pywrap`: Python wrapper generator

# SEE ALSO

For more information, visit the official LFortran documentation at https://docs.lfortran.org/.
