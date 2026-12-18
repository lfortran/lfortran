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
- `-O LEVEL`: Optimization level `1`, `2` or `3`; omit it for the default. It is accepted and does not change the generated code yet (see `--fast`). `-O0`, `-Os`, `-Ofast` and other values are rejected
- `--linker-arg=ARG`: Pass `ARG` to the linker, in command line order with the files, `-L` and `-l`; repeat it for each argument, for example `--linker-arg=-rpath --linker-arg=/opt/lib`. A linker option that takes a separate operand, such as `-rpath` or `-L`, takes it from the next `--linker-arg`; without one it is an error. An abbreviation of a GNU ld option, such as `--trace-sym`, or a name that linkers read differently after one dash, such as `-format`, is accepted only if each reading leaves every file a file; otherwise write its full name with two dashes
- `--pic`: Generate position independent code, as for a shared library; `--pic=false` and `--pie=false` cancel an earlier `--pic` or `--pie`, respectively
- `--pie`: Generate position independent code for an executable. It does not select a position independent executable link; use `--linker-arg=-pie` for that
- `--default-integer-kind=KIND`: Kind of the default integer type (`4` or `8`); kind 8 also selects `--descriptor-index-64`
- `--default-real-kind=KIND`: Kind of the default real type (`4` or `8`); double precision stays kind 8
- `--fixed-line-length=N`: Ignore text after column `N` (at least 7, default 72) of fixed-form lines; `none` (or `0`) uses the whole line. It does not select fixed form
- `--cpp`: Enable C preprocessing
- `--fixed-form`: Use fixed form Fortran source parsing
- `--fixed-form-infer`: Use heuristics to infer if a file is in fixed form
- `--no-prescan`: Turn off prescan
- `--show-prescan`: Show the source code after prescanning (and after C preprocessing with `--cpp`) and exit
- `--show-tokens`: Show tokens for the given file and exit
- `--show-ast`: Show AST for the given file and exit
- `--show-asr`: Show ASR for the given file and exit
- `--with-intrinsic-mods`: Show intrinsic modules in ASR
- `--show-ast-f90`: Show Fortran from AST for the given file and exit
- `--color=WHEN`: Color diagnostics and AST/ASR: `auto` (the default) colors
  only output to a terminal and not when the `NO_COLOR` environment variable
  is set to a non-empty value, `always` or `never`
- `--no-color`: Turn off colored diagnostics and AST/ASR (same as `--color=never`)
- `--no-indent`: Turn off Indented print ASR/AST
- `--tree`: Tree structure print ASR/AST
- `--json`: Print ASR/AST Json format
- `--clojure`: Print lossless ASR in canonical Clojure/EDN format
- `--no-member-names`: Omit ASR member names in Clojure/EDN output
- `--from-asr`: Parse the input file as ASR text
- `--verify-asr`: Parse and verify standalone ASR text without running passes
- `--verify-all-passes`: Verify ASR after every pass
- `--no-loc`: Skip location information in ASR/AST Json format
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
- `--show-gpu-kernel-source`: Show the GPU kernel source for the backend selected by `--gpu` and exit
- `--gpu-allow-cpu-fallback`: Run a parallel loop that uses a construct the selected GPU does not support (`real(8)` on Metal, `real(10)` or `real(16)`, or input/output) on the CPU with a warning, instead of failing compilation. A loop the GPU offloading pipeline cannot lower is still an error
- `--show-fortran`: Show Fortran translation source for the given file and exit
- `--show-stacktrace`: Show internal stacktrace on compiler errors
- `--symtab-only`: Only create symbol tables in ASR (skip executable stmt)
- `--time-report`: Show compilation time report
- `--save-temps`: Keep the temporary directory of the intermediate files and print its path
- `--clean-temp`: Remove the temporary directories of compiler runs that were killed (whose process no longer exists) on this host and exit
- `--static`: Create a static executable
- `--warnings[=SELECTOR]`: Report the selected warning or group of warnings (see `--help=warnings`); without `SELECTOR`, restore the default warnings
- `--no-warnings[=SELECTOR]`: Do not report the selected warning or group; without `SELECTOR`, turn off all warnings
- `--warnings-as-errors[=SELECTOR]`: Make the selected reported warnings errors; without `SELECTOR`, all of them
- `--no-warnings-as-errors[=SELECTOR]`: Keep the selected reported warnings warnings; without `SELECTOR`, all of them. A warning name takes precedence over a group, and a group over the global options; among options of the same precedence, the last one wins
- `--style-suggestions`: Enable style suggestions
- `--no-style-suggestions`: Turn off style suggestions
- `--no-error-banner`: Turn off error banner
- `--continue-compilation`: Collect error messages and continue compilation after encountering semantic errors
- `--error-format TEXT=human`: Control how errors are produced (human, short)
- `--backend TEXT=llvm`: Select a backend (llvm, cpp, x86, wasm, fortran)
- `--device-compiler TEXT=nvcc`: Toolchain driver used to compile and link GPU device code
- `--openmp`: Enable OpenMP
- `--separate-compilation`: Generate object code into .o files
- `--rtlib`: Include the full runtime library in the LLVM output
- `--fast`: Optimize for best performance on the host CPU (disable strict standard compliance)
- `--fast-safe`: Optimizations of `--fast`, with runtime checks on. Cannot be combined with `--fast`
- `--linker TEXT`: Linker for the LLVM backend. The default on Linux and macOS is the built-in LLD. An MLIR build keeps the external driver. `clang` and `gcc` select an external compiler driver
- `--linker-path TEXT`: Directory of an external linker
- `--target TEXT`: Generate code for the given target
- `--arch TEXT`: Generate code for the selected instruction-set architecture (`native` for the host)
- `--cpu TEXT`: Generate and tune code for the selected CPU (`native` for the host); `--arch` and `--tune` override its parts
- `--tune TEXT`: Tune code for the selected CPU without changing the instruction set (`native` for the host)
- `--code-model TEXT`: Select the LLVM code model (`tiny`, `small`, `kernel`, `medium`, `large`); every value given must be supported by the target, the last one is used
- `--print-targets`: Print the registered targets
- `--implicit-typing`: Allow implicit typing
- `--no-implicit-typing`: Disable implicit typing
- `--implicit-interface`: Allow implicit interface
- `--implicit-argument-casting`: Allow implicit argument casting
- `--no-implicit-argument-casting`: Disable implicit argument casting
- `--print-leading-space`: Print leading white space if format is unspecified
- `--interactive-parse`: Use interactive parse
- `--verbose`: Print debugging statements
- `--dump-all-passes`: Apply all the passes and dump the ASR into a file
- `--dump-all-passes-fortran`: Apply all passes and dump the ASR after each pass into a Fortran file
- `--cumulative`: Apply all the passes cumulatively till the given pass
- `--realloc-lhs-arrays`: Reallocate left hand side automatically for arrays
- `--no-realloc-lhs-arrays`: Do not reallocate left hand side automatically for arrays
- `--module-mangling`: Mangles the module name
- `--global-mangling`: Mangles all the global symbols
- `--intrinsic-mangling`: Mangles all the intrinsic symbols
- `--all-mangling`: Mangles all possible symbols
- `--bindc-mangling`: Mangles functions with ABI bind(c)
- `--apply-fortran-mangling`: Mangle symbols with Fortran supported syntax
- `--mangle-underscore`: Mangles with underscore
- `--legacy-array-sections`: Enables passing array items as sections if required, and lets the elements of a dummy array whose last dimension is `1`, as in `a(lda, 1)`, be referenced past that dimension, as for an assumed-size `a(lda, *)`
- `--ignore-pragma`: Ignores all the pragmas
- `--stack-arrays`: Allocate automatic arrays on the stack, including eligible
  private numeric function-result temporaries and numeric elementwise-expression
  temporaries passed to `CALL` statements. Temporary bounds are evaluated at
  the original statement, and their storage is reclaimed at statement exit.
  User-declared allocatables and allocatable or pointer function results retain
  their allocation semantics.

A boolean option such as `--pic` can also be given a value, as in
`--pic=false`: `true` or `false` (also `1` or `0`, `yes` or `no`, `on` or
`off`). Every value given is checked. Of the pairs `--style-suggestions` and
`--no-style-suggestions`, `--implicit-typing` and `--no-implicit-typing`,
`--implicit-argument-casting` and `--no-implicit-argument-casting`, and
`--realloc-lhs-arrays` and `--no-realloc-lhs-arrays`, and of the values of
`--separate-compilation`, `--fixed-form`, `--implicit-interface`,
`--print-leading-space`, `--logical-casting` and `--legacy-array-sections`,
the last one given wins, also over the preset of `--std`;
`--no-implicit-typing=false` is `--implicit-typing`. A deprecated spelling
counts as its replacement. Of `--pic` and `--pie`, the last one given selects
the relocation model. `--cpp` and `--no-cpp` cannot be given together.

# DEPRECATED OPTIONS

These spellings still work for now and will be removed; see the migration
notes in the user guide (https://docs.lfortran.org/en/usage/).

- `--march=VALUE`, `--mcpu=VALUE`, `--mtune=VALUE`: use `--arch=VALUE`, `--cpu=VALUE`, `--tune=VALUE`
- `--disable-implicit-argument-casting`, `--disable-realloc-lhs-arrays`, `--disable-implicit-typing`: use `--no-implicit-argument-casting`, `--no-realloc-lhs-arrays`, `--no-implicit-typing`
- `-fdefault-real-8`, `-fdefault-integer-8`: use `--default-real-kind=8`, `--default-integer-kind=8`
- `-fdefault-double-8`: omit it; double precision already stays kind 8
- `--generate-object-code`: use `--separate-compilation`
- `-fPIC`, `-fPIE`: use `--pic`, `--pie`
- `-Wl,ARG1,ARG2`: use `--linker-arg=ARG1 --linker-arg=ARG2`

# ENVIRONMENT

- `TMPDIR`: Directory for the private temporary directory
  `lfortran-<host>-<pid>-XXXXXX` of the intermediate files of an invocation
  (default `/tmp`). The directory is removed when the compiler finishes or
  fails, and when it is ended by a signal that it can catch (an interrupt such
  as `SIGINT`, `SIGQUIT`, `SIGTERM` or `SIGHUP`, a crash, or `SIGXCPU` or
  `SIGXFSZ`), unless `--save-temps` is given. After `SIGKILL` or a power loss,
  `--clean-temp` removes it.

# SUBCOMMANDS

- `fmt`: Format Fortran source files.
- `kernel`: Run in Jupyter kernel mode.
- `mod`: Fortran mod file utilities.
- `pywrap`: Python wrapper generator

# SEE ALSO

For more information, visit the official LFortran documentation at https://docs.lfortran.org/.
