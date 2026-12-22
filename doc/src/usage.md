# LFortran User Guide

## About LFortran

LFortran's goal is an implementation of the latest Fortran standard (currently F2018) with
some added extensions.  It works on Linux, macOS, most BSDs and on Windows.

The LFortran compiler consists of the following components:

* The LFortran compiler itself.
* A runtime library supporting language elements and intrinsic functions.
* Several module definitions which define the external environment and
  supply particular details about the computer running the program.
* The capability to read additional module definitions which define
  the interfaces to external libraries such as OpenMPI.
* Generation of executable code with the LLVM compiler infrastructure.
* Generation of C, C++, WebAssembly or Julia code.
* Interactive usage via LLVM JIT
* Source file formatting (`lfortran fmt`).

## Standards

The LFortran compiler is currently in the alpha stage and is actively under development. It is designed to support the following Fortran standards and modes:

Supported Standards:

* ISO Fortran 2023 (`--std=f23`): Partial support for the latest Fortran 2023 features. Use this option to enable conformance to Fortran 2023 where supported.
  Conditional expressions (10.1.2.3), written `( cond ? a : b )`, are supported and are accepted in every mode. They are executable expressions only: 10.1.11 and 10.1.12 do not list a conditional expression among the primaries a specification expression or a constant expression may contain, so it is rejected in a `KIND=`, a `LEN=`, an array bound and an initialization expression; use `merge` there.
  Conditional arguments (15.5.1, 15.5.2.3) are supported too. In an actual argument position the same syntax selects the actual argument itself, so a consequent that is a variable is passed by reference and stays definable, and a consequent of `.NIL.` leaves an optional dummy argument not present: `call sub( ( x<5 ? x : y ), ( have_edge ? edge : .NIL. ) )`.
* Legacy Mode (`--std=legacy`): Allows compilation of older Fortran codebases that use non-standard or deprecated syntax.
* LFortran Mode (`--std=lf`): Default mode focusing on modern Fortran features, including experimental extensions beyond the current standards.

## Extensions

The extensions are currently in development and are planned to include:

* Global Scope (statements outside of a program block).
* Interactive Fortran (in alpha).
* Jupyter integration.
* Support for GPUs and other accelerators.
* Type inference (`:=` operator and `--infer` mode).

### Type Inference with `:=`

**Experimental, subject to change.**

The `:=` operator declares a new variable whose type is inferred from the
right-hand side. It is closely inspired by Go's short variable declaration
(`:=`), where it is the dominant way to declare local variables. The
rationale is the same: when the right-hand side already communicates the
type, repeating it on the left is redundant noise. `:=` makes declarations
visible at a glance without requiring the programmer to spell out types
that the compiler can deduce.

`:=` is not standard Fortran syntax. It is an LFortran-specific extension,
and the compiler emits a warning on each use to make this clear. The
`--infer` flag suppresses the warning.

```fortran
x := 42              ! integer
y := 3.14d0          ! real(8)
z := (1.0d0, 2.0d0)  ! complex(8)
vals := [1, 2, 3]    ! integer, dimension(3)
p := point_t(0.0, 0.0)  ! type(point_t)
```

#### Rules

`:=` always declares a new variable. It never assigns to an existing one.

```fortran
x := 5
x = 10     ! ok: plain assignment to existing variable
x := 10    ! error: x is already declared in this scope
```

```fortran
integer :: x
x := 5     ! error: x is already declared
```

Inner blocks may shadow outer variables:

```fortran
x := 5
block
    x := "hello"   ! ok: new x in inner scope
end block
! outer x is still integer 5
```

Supported right-hand sides: integer, real, complex, logical, character
scalars; fixed-size arrays when dimensions are compile-time constants;
derived types via structure constructors or typed expressions.
The inferred kind matches the expression (`3.14d0` produces `real(8)`).

#### Inferred loop indices

`:=` can also declare a `DO` control variable from the scalar integer
initial bound, preserving its kind:

```fortran
real :: arr(10)
do i := 1, 10
    tmp := real(i)
    arr(i) = tmp
end do
```

As with an ordinary local `:=` declaration, `i` and `tmp` belong to the
containing procedure, main program, or explicit `BLOCK`, not a new implicit
loop scope. They cannot redeclare a local name; the assignments execute on
each applicable iteration. Bounds and an optional step otherwise use ordinary
`DO` semantics, including evaluating the initial bound only once.

An array constructor can infer its own implied-`DO` index:

```fortran
arr := [(real(i), i := 1, 10)]
```

Here `i` is local to the implied-`DO`, like a Fortran array-constructor
index. It does not declare or modify an enclosing `i`. Nested implied loops
must use distinct index names. Both forms retain `:=` in the AST and source
output, but lower to ordinary typed ASR loops; backends do not infer types.

#### Guidance

Use `:=` when the type is evident from the right-hand side:

```fortran
cfg := load_config("input.nml")
origin := point_t(0.0, 0.0)
coeffs := [1.0d0, 0.5d0, 0.25d0]
```

Use explicit declarations when the type matters for clarity or safety:

```fortran
real(dp) :: result
result = compute(data)    ! reader sees the type; catches signature changes

integer :: i, n           ! simple counters are clearer with explicit types
```

#### `--infer` mode

`--infer` enables a second, more permissive form of inference: the first
plain `=` to an undeclared name declares it, like a scripting language.
This is intended for interactive and notebook use.

| Feature | Syntax | Declares | Intended for |
|---------|--------|----------|--------------|
| `:=` | `x := expr` | Always | Production code |
| `--infer` | `x = expr` | On first use | Interactive / notebooks |

`:=` works independently of `--infer`. When both are active, either form
declares, but `:=` makes the intent explicit.

## Interactive Compiler

LFortran supports an interactive mode; just run the `lfortran` command
to start it.

### Sharing a session

The prompt is a Jupyter client. It runs its cells in a Jupyter kernel that it
starts, and it tells where the kernel's connection file is, so that other
clients can join the session, with its variables, procedures and modules:
another prompt, `jupyter console --existing FILE` or any Jupyter client.

```console
$ lfortran
...
  * Others can join with `lfortran --connect /tmp/lfortran-0123abcd.json`
>>>
$ lfortran --connect /tmp/lfortran-0123abcd.json
```

A kernel can also be started on its own; it writes the connection file if it
does not exist and runs until a client shuts it down, or until Ctrl-C or
SIGTERM:

```console
$ lfortran kernel -f session.json
$ lfortran --connect session.json
```

The kernel runs one cell at a time. The requests that wait while a cell runs
are taken in turns, one from each client in the order the clients connected:
each client's cells run in the order it sent them, and one client's queued cells
do not all run ahead of a cell that another client sent. The order between
cells that different clients sent while the kernel was busy is not otherwise
defined. Clients
subscribe to every cell's output, as in Jupyter: at a terminal, the prompt shows
another client's cell, marked `[other client]`, and its published output even
while idle or editing, preserving the current input and cursor. Redirected
input retains blocking reads; it does not refresh while waiting for input.
Output fragments share a transcript line until a newline; a carriage return
moves within that line without erasing its untouched suffix.
Wrapping uses LLVM's Unicode terminal-cell widths, including wide CJK glyphs
and zero-width combining marks, rather than counting UTF-8 bytes or scalars.
Terminal-specific emoji/grapheme and ambiguous-width settings may differ from
these widths. The editor supports SGR styling, not arbitrary terminal control
sequences. Unsupported controls, invalid UTF-8, and unfinished sequences when
leaving a cell produce an explicit error. Retained incomplete sequences,
styling metadata per refresh, and a final-cell combining cluster are each
limited to 64 KiB; rejection restores terminal mode and cursor visibility.
A cell's output is shown when the cell finishes or reads input. A cell that fails,
including one interrupted with `KeyboardInterrupt`, aborts the cells waiting
behind it, unless the failing request was sent with `stop_on_error=false`.
Newly submitted cells can run after interruption with either setting.
Delivery is not guaranteed if a client cannot consume output fast enough.
Once more than 64 MiB of output waits for a client, the built-in kernel drops
the oldest of it, not the newest, and puts a notice in its place, so that a
prompt that was idle or slow still shows the output of its own next cell. A
single message larger than that is dropped whole like any other if it has not
started sending, but one that has started sending is sent to completion: the
part of it not yet sent cannot be dropped. While it is still being sent, the
latest output is kept and earlier output is replaced by that notice, so nothing
is lost silently and memory stays bounded.

On Linux and macOS, a runtime error, such as an index out of bounds or a
failed READ without `iostat=`, ends only its cell: the cell shows the error
and fails with a `RuntimeError`, and the session goes on. Elsewhere, and with
`--openmp`, it stops the kernel, as it stops a program.

A READ asks the client that ran the cell. If that client disconnects, the
READ fails with an I/O error: a READ with `iostat=` gets it and the cell goes
on; any other READ fails with a runtime error. STOP, ERROR STOP and a crash
stop the kernel. A kernel that stops ends the session of every client; the
prompt that started it then exits with the kernel's exit status, as it did
when it ran its cells itself.

The prompt that starts a kernel ends that kernel when the prompt exits, and
removes the connection file. Exiting ends the kernel while another client is
still connected, and during a cell that does not return. On Linux and macOS,
at the idle prompt, as in IPython, Ctrl-C discards the line being edited and
shows a new prompt; Ctrl-D on an empty line exits. During a cell, Ctrl-C
interrupts it, also while it waits for input in a READ: the cell stops with a
`KeyboardInterrupt`, and the prompt and the session's state remain. Pressing
it again soon after only repeats the interrupt. A cell that cannot be
interrupted, such as one inside a long call into C code, keeps running. After
two seconds the prompt then says so, and one more Ctrl-C ends the prompt and
the kernel it started, losing the session's state. This is the way to stop a
cell that does not return; a prompt that only joined ends but leaves the
kernel running. When the prompt does not read a terminal, Ctrl-C at the idle
prompt ends the prompt and the kernel. On Windows, Ctrl-C ends the prompt and
the kernel. The kernel also stops, removing the connection file,
when that prompt cannot end it, such as when its terminal closes or it is
killed with `kill -9`. A prompt that only joins, with
`lfortran --connect FILE`, leaves the kernel running; that session lasts
until the kernel itself stops. Jupyter's Interrupt stops a
running cell in the built-in and the Xeus kernel on Linux and macOS, also while it waits
for input in a READ. What the cell did before it was interrupted stays done
(variables it assigned, output it wrote); it is not rolled back, and what it
allocated and did not free leaks. A single long call into foreign code still
runs until it returns. The commands that `execute_command_line` runs are
ended with it, unless the kernel is the foreground job of a terminal, where
Ctrl-C at that terminal reaches the command instead. See
[interactive evaluation](interactive_evaluation.md) for how a cell is
interrupted and the limits. Whoever can read the connection file can run
code as its owner. The file is readable by its owner only.

The client is LFortran's own. The kernel is LFortran's own implementation of
the Jupyter messaging protocol (ZeroMQ over TCP with HMAC-SHA256 signatures),
which needs no third-party library. In a build with `WITH_XEUS=yes`,
`lfortran` and `lfortran kernel` both run the Xeus kernel, and the prompt
still ends that kernel when it exits. It uses Xeus's split server, which reads
control messages on their own thread, so an interrupt reaches a running cell.
For TCP/IPv4 connections, it uses LFortran's stdin channel, so that an
interrupt ends a READ that waits for input; with other transports, a READ
waits for its input before an interrupt takes effect. A cell that fails aborts the requests
already waiting with an error reply and no idle status, so a client that
waits for the aborted cell to become idle waits with it. See
`src/lfortran/jupyter.cpp` and `src/lfortran/fortran_kernel.cpp`.

## Invoking LFortran

The LFortran compiler supports numerous command-line flags to select
compilation options, output options, link options and so on.

### Compiler information

* `--show-targets`, Show the registered CPU targets
* `--show-c-include-dir`, Show the directory containing `ISO_Fortran_binding.h`
* `--version`, Show the current version

### Source code format

* `--fixed-form`, Parse the file assuming Fortran 66 format (6 spaces)
* `--fixed-form-infer`, Use heuristics to infer if a file is in fixed form
* `--fixed-line-length=<n>`, Ignore text after column `<n>` (at least 7, default 72) of fixed-form lines; `--fixed-line-length=none` (or `--fixed-line-length=0`) uses the whole line. It does not select fixed form

### Source code processing

* `--cpp`, Enable C preprocessing
* `-E`, Preprocess only; do not compile, assemble or link

With `--cpp`, `#line <number> ["filename"]` and numeric line markers
(`# <number> ["filename"]`) set the logical location used by `__LINE__` and
`__FILE__`. Numeric markers can also have flags after the filename. The number
applies to the following source line; omitting the filename keeps the current
logical name. Filename operands are C string literals: escapes such as `\056`
and `\x2E` are decoded before updating the logical name. A decoded NUL terminates
the logical filename. Whitespace between
the line number and the opening filename quote is optional. C block comments
separate directive tokens, but remain literal inside quoted filenames.
Standard `#line` operands support macro expansion using C string-literal
quoting, including escaped quotes; numeric-marker operands are not expanded.
Builtins in continued directives retain their operand locations, including
lines crossed by block comments.
Newlines in logical filenames are re-escaped when emitting `__FILE__`.
Generated filename strings remain single tokens during macro rescanning;
macro-like text inside them is not expanded.
These locations also apply inside macro expansions. An included file has its
own logical location, and returning from it restores the including file's
location. Logical filenames do not change include search paths. This controls
builtin macro values, not parser diagnostic remapping.

### Other inputs

* `-D <macro>=<value>` Define a macro (or 1 if <value> omitted)
* `-U <macro>` Undefine a macro, including a predefined one such as
  `__LFORTRAN__`; `-D` and `-U` options apply in command line order, so
  `-DX -UX` leaves `X` undefined and `-UX -DX` defines it
* `-I <value>`, Include path for `include` statements
* `-L <value>`, Library path for shared libraries
* `-l <value>`, Link library naming a linkable shared library
* `--linker-arg=<arg>`, Pass `<arg>` to the linker. Repeat it for each argument, for example `--linker-arg=-rpath --linker-arg=/opt/lib`. The files, `-L`, `-l` and `--linker-arg` reach the linker in command line order, so `--linker-arg=--whole-archive -lfoo --linker-arg=--no-whole-archive` applies to `foo` only. A file after `--` stays a file for the linker even if its name starts with `-`

### Compiler feature selections

LFortran is meant to be used with no options at all: the default build is a
debug configuration with runtime checks (including array bounds checking) on.
For a release build, pass `--fast`; add `--no-fast-math` if the code does not
work with fast math (it then keeps IEEE `NaN`/`Inf` semantics); use
`--fast-safe` for `--fast`-style optimizations with every runtime check kept
on. The `-O<level>` option exists mainly because many build tools (CMake and
others) pass it; it is accepted and wired to the corresponding LLVM settings,
but the options above are the recommended ones.

* `--fast`, Optimize for best performance on the host CPU (disable strict standard compliance; alias: `-Ofast`). Runs LLVM `-O3` plus ASR fast passes and implies native CPU selection (`--cpu=native`) unless `--arch`, `--cpu`, `--tune`, or `--target` is specified. Runtime checks are off (`--bounds-check` to enable), and LLVM is told that the corresponding errors cannot happen (`nsw`, `noalias`, TBAA, and fast-math `nnan`/`ninf`; pass `--no-fast-math` to preserve IEEE `NaN`/`Inf` semantics).
* `--fast-safe`, The optimizations of `--fast`, with every runtime check still on. LLVM is not told that a runtime error cannot happen, so a failing check is reported instead of becoming undefined behavior. It selects the native CPU the same way `--fast` does. It cannot be combined with `--fast` or `-Ofast`. `--bounds-check` and `--no-bounds-check` override the check either mode would select.
* `--fast-math`, `--no-fast-math`, Allow or disable fast-math optimizations (preserve IEEE `NaN`/`Inf` semantics with `--no-fast-math`) when using `--fast` or `-Ofast`.
* `--bounds-check`, `--no-bounds-check`, Enable (default) or disable runtime array bounds checking. `--strict-bounds-check` additionally requires exact array sizes in procedure calls.
* `-O<level>`, Optimization level: `0` (default), `1`, `2`, `3`, `s` (optimize for size), or `fast` (alias for `--fast`). Accepted mainly for compatibility with build tools that pass it (CMake, for example, often passes `-O2`); prefer `--fast` for release builds. Without `-O` or with `-O0`, the LLVM backend runs no IR optimizations (WebAssembly targets keep LLVM's default code generation level so the number of locals per function stays within engine limits). Levels `-O1`, `-O2`, `-O3`, and `-Os` wire directly to LLVM optimization levels while keeping runtime array bounds checking on (`--no-bounds-check` to disable), preserving IEEE floating-point semantics (no fast-math), and targeting a portable CPU (no `--cpu=native`). When repeated, the last `-O` flag wins.
* `--implicit-arg-cast`, Allow implicit argument casting; `--no-implicit-arg-cast` disables it
* `--default-integer-kind=<kind>`, Kind of the default integer type (`4` or `8`). Kind 8 also selects `--descriptor-index-64`
* `--default-real-kind=<kind>`, Kind of the default real type (`4` or `8`). Double precision stays kind 8
* `--max-proc-thunks <K>`, The number of instances of a procedure that can be active at the same time while holding procedure values of its internal procedures (default 8); see [Procedure values of internal procedures](#procedure-values-of-internal-procedures)
* `--implicit-interface`, Allow implicit interface
* `--implicit-typing`, Allow implicit typing; `--no-implicit-typing` disables it
* `--openmp`, Enable OpenMP
* `--leading-space`, Print leading white space if format is unspecified
* `--realloc-lhs`, `--no-realloc-lhs`, Reallocate (or do not reallocate) left hand side automatically on assignment
* `--mangle=<list>`, Comma-separated symbol mangling options (`mod`, `intrinsic-mod`, `global`, `intrinsic`, `bindc`, `fortran`, `underscore`, `underscore-ext`, `all`)
* `--target <value>`, Generate code for the given target
* `-sSETTING[=VALUE]` or `-s SETTING[=VALUE]`, Forward a setting to the Emscripten driver when linking with an LLVM-based backend and `--target=wasm32-unknown-emscripten`. Repeat for multiple settings, for example `-sMODULARIZE -sEXPORT_ES6`. User settings follow the default stack and memory settings, so they can override them. Quote list or string values as single shell arguments, for example `"-sEXPORTED_RUNTIME_METHODS=['ccall','cwrap']"`. These settings are not host linker arguments; `--linker-arg` forwarding is unchanged.
* `--arch <value>`, Select the instruction-set architecture. Use `native` for the host ISA.
* `--cpu <value>`, Select both the CPU instruction set and scheduling model. Use `native` for the host CPU. An explicit `--arch` or `--tune` overrides the corresponding part, in either order.
* `--tune <value>`, Select the CPU scheduling model without changing the instruction set. Use `native` for the host CPU.
* `--code-model <model>`, Select the LLVM code model (`tiny`, `small`, `kernel`, `medium`, `large`; target-dependent, e.g. `--code-model=medium` on x86-64 for programs with more than 2 GB of static data). Every value given is validated; the last one is used.
* `--pic`, Generate position independent code, as for a shared library.
* `--pie`, Generate position independent code for an executable. It does not select a position independent executable link; add `--linker-arg=-pie` for that. WebAssembly targets keep their static relocation model.
* `--backend` flag is used to specify the target backend for code generation in LFortran. The supported backends are:
  
  - `llvm`: The most advanced and default backend, used for generating LLVM IR or machine code through LLVM.
  - `wasm`: For generating `Webassembly` via our custom `wasm` backend.
  - `c`: For generating C code.
  - `cpp`: For generating C++ code (requires the Kokkos library).
  - `x86`: For generating x86 machine code directly (without LLVM).
  - `fortran`: For generating Fortran code.
  - `julia`: For generating Julia code.

### Compiler text outputs

* `--error-format <value>`, Control how errors are produced (human, short)
* `--error-banner`, `--no-error-banner`, Show (default) or turn off error banner
* `--warnings[=<selector>]`, `--no-warnings[=<selector>]`, Report or hide the selected warning or group of warnings; see [Warnings](#warnings)
* `--warnings-as-errors[=<selector>]`, `--no-warnings-as-errors[=<selector>]`, Make the selected reported warnings errors, or keep them warnings
* `--style-warnings`, `--no-style-warnings`, Enable (default) or turn off style warnings
* `-S`, Emit assembly, do not assemble or link
* `--time-report`, Show compilation time report
* `-v`, Be more verbose

### Compiler binary outputs

* `-c`, Compile and assemble, do not link
* `--separate-compilation`, Generate object code into .o files
* `-J <value>`, Where to save mod files
* `-o <value>`, Specify the file to place the compiler's output into
* `--static`, Create a static executable
* `--save-temps`, Keep the temporary directory of the intermediate files and print its path; see [Temporary files](#temporary-files)
* `--clean-temps`, Remove the temporary directories of compiler runs that were killed and exit; see [Temporary files](#temporary-files)

### Compiler debugging

A number of command-line options select various text outputs useful
for debugging the compiler.  See `lfortran --help` for a list.

### Warnings

`lfortran --help=warnings` lists every warning, its group and its default.
A selector is a warning name or a group:

* `implicit-save`, a variable is initialized in its declaration and therefore
  has the `save` attribute implicitly (on by default)
* `deprecated-option`, a temporary compatibility spelling of a command line
  option is used (on by default, except for the quiet spellings that are
  reported only on request; see
  [Migrating from older options](#migrating-from-older-options))
* `all`, every warning, including the ones that are off by default
* `extra`, the warnings that are off by default in some cases

Without a selector, `--warnings` restores the default of every warning and
the other options apply to every warning. A warning name takes precedence over
a group, and a group over the global options; among options of the same
precedence, the last one wins. A hidden warning is never made an error. For
example, `--no-warnings --warnings=implicit-save` reports only that warning,
and `--warnings-as-errors --no-warnings-as-errors=deprecated-option` makes
every reported warning an error except the deprecated options. Each
diagnostic names the option that selects it:

```text
warning: '--mcpu=native' is deprecated; use '--cpu=native' instead [--warnings=deprecated-option]
```

Style warnings are controlled separately by `--style-warnings` and
`--no-style-warnings`, and are never made errors.

### Migrating from older options

The following spellings are deprecated and hidden from `--help`. They remain
functional as compatibility aliases so existing build scripts continue to work,
selecting the same setting as their canonical replacements with identical
validation. Each one is diagnosed at most once per invocation under the
`deprecated-option` warning:

| Deprecated option | Canonical replacement | Warning behavior |
|---|---|---|
| `--march=VALUE` | `--arch=VALUE` | Warns by default |
| `--mcpu=VALUE` | `--cpu=VALUE` | Warns by default |
| `--mtune=VALUE` | `--tune=VALUE` | Warns by default |
| `--disable-implicit-argument-casting` | `--no-implicit-arg-cast` | Warns by default |
| `--disable-realloc-lhs-arrays` | `--no-realloc-lhs` | Warns by default |
| `-fdefault-real-8` | `--default-real-kind=8` | Warns by default |
| `-fdefault-double-8` | omit it; double precision already stays kind 8, even with `--default-real-kind=8` | Warns by default |
| `--generate-object-code` | `--separate-compilation` (not `-c`) | Warns by default |
| `--dump-all-passes` | `--dump-passes` | Warns by default |
| `--dump-all-passes-fortran` | `--dump-passes-f90` | Warns by default |
| `--clean-temp` | `--clean-temps` | Warns by default |
| `--module-mangling` | `--mangle=mod` | Warns by default |
| `--intrinsic-module-mangling` | `--mangle=intrinsic-mod` | Warns by default |
| `--global-mangling` | `--mangle=global` | Warns by default |
| `--intrinsic-mangling` | `--mangle=intrinsic` | Warns by default |
| `--all-mangling` | `--mangle=all` | Warns by default |
| `--bindc-mangling` | `--mangle=bindc` | Warns by default |
| `--apply-fortran-mangling` | `--mangle=fortran` | Warns by default |
| `-fPIC` | `--pic` | Quiet by default |
| `-fPIE` | `--pie` | Quiet by default |
| `-Wl,ARG1,ARG2` | `--linker-arg=ARG1 --linker-arg=ARG2`, one per argument, in order | Quiet by default |
| `-fdefault-integer-8` | `--default-integer-kind=8` | Quiet by default |
| `--disable-implicit-typing` | `--no-implicit-typing` | Quiet by default |
| `--no-color` | `--color=never` | Quiet by default |
| `--array-bounds-checking`, `--no-array-bounds-checking` | `--bounds-check`, `--no-bounds-check` | Quiet by default |
| `--strict-array-bounds-checking` | `--strict-bounds-check` | Quiet by default |
| `--realloc-lhs-arrays`, `--no-realloc-lhs-arrays` | `--realloc-lhs`, `--no-realloc-lhs` | Quiet by default |
| `--implicit-argument-casting`, `--no-implicit-argument-casting` | `--implicit-arg-cast`, `--no-implicit-arg-cast` | Quiet by default |
| `--logical-casting` | `--logical-cast` | Quiet by default |
| `--style-suggestions`, `--no-style-suggestions` | `--style-warnings`, `--no-style-warnings` | Quiet by default |
| `--print-targets` | `--show-targets` | Quiet by default |
| `--print-c-include-dir` | `--show-c-include-dir` | Quiet by default |
| `--show-gpu-kernel-source` | `--show-gpu-kernel` | Quiet by default |
| `--verify-all-passes` | `--verify-passes` | Quiet by default |
| `--with-intrinsic-mods` | `--intrinsic-mods` | Quiet by default |
| `--print-leading-space` | `--leading-space` | Quiet by default |
| `--continue-compilation` | `--keep-going` | Quiet by default |
| `--internal-procedure-thunks=N` | `--max-proc-thunks=N` | Quiet by default |
| `--device-compiler=CMD` | `--gpu-compiler=CMD` | Quiet by default |
| `--gpu-allow-cpu-fallback` | `--gpu-cpu-fallback` | Quiet by default |
| `--gpu-loop-transforms=LIST` | `--gpu-loop-opts=LIST` | Quiet by default |
| `--gpu-split-min-iterations=N` | `--gpu-split-min=N` | Quiet by default |
| `--mangle-underscore` | `--mangle=underscore` | Quiet by default |
| `--mangle-underscore-external` | `--mangle=underscore-ext` | Quiet by default |

The quiet spellings are still widely used by build tools, wrappers, and user
scripts (CMake, fpm, Spack, LAPACK ILP64 builds, the Fortran Playground, and
existing CI scripts), so they do not emit a warning unless explicitly
requested with `--warnings=deprecated-option`, `--warnings=extra`, or
`--warnings=all`. Each one will begin warning by default once the tools that
generate it have migrated; the schedule is tracked in
[#21043](https://github.com/lfortran/lfortran/issues/21043) and
[#21213](https://github.com/lfortran/lfortran/issues/21213).

Control deprecation diagnostics with the `deprecated-option` selector:

* `--no-warnings=deprecated-option` suppresses all deprecated-option warnings.
* `--warnings=deprecated-option` (or `--warnings=extra` / `--warnings=all`)
  enables reporting for all deprecated options, including the five quiet ones.
* `--warnings-as-errors=deprecated-option` (or `--warnings-as-errors`) turns
  reported deprecated-option warnings into errors; combine with
  `--warnings=deprecated-option` to make the quiet spellings errors too.

`--mcmodel=VALUE` is now `--code-model=VALUE`, and
`-ffixed-line-length-N` is now `--fixed-line-length=N`
(`-ffixed-line-length-none` and `-ffixed-line-length-0` are
`--fixed-line-length=none`). The old spellings of these two options are
already retired and rejected with a hint naming the replacement. Other `-f`,
`-m` and `-W` options, such as `-Wall` or `-Werror`, are rejected; use the
warning options above and `--linker-arg`. An empty linker argument, as in
`-Wl,-rpath,,`, `-Wl,a,,b` or `--linker-arg=`, is rejected.

## Examples

The following commands and code demonstrate basic operation of the compiler.

```
lfortran helloworld.f90
Hello World!

lfortran -o hw helloworld.f90
./hw
Hello World!

cat helloworld.f90
program hello_world
    implicit none
    write (*, *) 'Hello World!'
end program hello_world

```

Here is a simple example with a module:

```
lfortran -c varray.f90
lfortran usev.f90
 sum is    7.20000000e+01

cat varray.f90
module varray
    integer :: nsize
end module varray

cat usev.f90
program usev
    use varray
    real, allocatable, dimension(:) :: A
    integer :: i
    nsize = 8
    allocate(A(nsize))
    do i = 1, nsize
        A(i) = 2.0*i
    end do
    print *, " sum is ", (A(1)+A(nsize))*nsize/2.0
    deallocate(A)
end program usev

```


The compile command for the module requires `-c` to avoid automatic running
of the code.


## Formatting Fortran source files

The `lfortran` compiler will automatically format source files with the `fmt`
option.  You can select auto-indent for modules, and in-place update of
the Fortran source file with the `-i` option (use with caution!).

```
lfortran fmt varray.f90
module varray
integer :: nsize
real, allocatable, dimension(:) :: A
end module varray
```

Or add spaces and indentation as follows:

```
lfortran fmt --spaces 4 --indent-unit varray.f90
module varray
    integer :: nsize
    real, allocatable, dimension(:) :: A
end module varray
```

## Selecting the C Compiler

The C backend (`--backend=c`) uses the same C compiler for compiling generated
C and linking the executable. It selects `LFORTRAN_CC` when set, otherwise
`CC`, otherwise `gcc`. This honors the compiler selected by a build environment
such as Pixi. Use `LFORTRAN_CC` to override that selection for LFortran alone:

```bash
CC=clang lfortran --backend=c hw.f90 -o hw
LFORTRAN_CC=gcc lfortran --backend=c hw.f90 -o hw
```

The C and C++ backends also use this selection when compiling empty C objects
for module-only source files, retaining `cc` as the default when neither
variable is set. This does not change the C++ compiler used for generated C++.

The LLVM backend links Linux and macOS executables itself, with LLD built
into the `lfortran` binary. On Linux, the default dynamic link
(`--linker-crt=lfortran`) uses LFortran's startup code, LLVM compiler-rt
and the host `libc.so.6` and `libm.so.6`. Pixi supplies compiler-rt at build
time. Its builtins are linked statically, so running the resulting program
does not require a compiler-rt installation. For single and double complex
division, LFortran uses a wider division when the target provides enough
exponent range. Extended and binary128 complex division track the exponents
of intermediate products separately to avoid overflow.
For mixed-language programs that need GCC-specific helpers such as
`__morestack`, the default linker also searches a matching `libgcc.a` after
compiler-rt if one is installed.

For default dynamic links, LLD searches user library directories, including
those passed with `--linker-arg=-L<dir>`, before the system directories. If a development
file such as `librt.so` or `librt.a` is missing, the linker scripts in
`crt/host-libs/` beside the LFortran runtime resolve `-lrt` to the installed
`librt.so.1`. This also works for library requests in linker scripts and
forwarded linker flags. The scripts have stable paths so linker dependency
files remain valid for incremental builds.

Legacy `.init` and `.fini` code runs as with the system C startup files on
x86_64, AArch64 and ppc64le; RISC-V glibc does not use legacy
`DT_INIT`/`DT_FINI` by default. An executable's explicit
`--linker-arg=--init=setup` selects `setup` instead of `_init`, including for PIE
links. LFortran's `crt1.o` also supplies glibc's
`__data_start` and weak `data_start` symbols. The bundled CRT objects and
nonshared fallback archive remain native objects even when the compiler itself
is built with IPO/LTO.
For dynamic and static links using compiler-rt with LLD 10 through 15,
LFortran supplies a compatible `crtbegin` object that lets the unwinder
use the ELF frame header. This avoids a frame relocation bug in those LLD versions.

Packagers can set `-DLFORTRAN_COMPILER_RT_DIR=<directory>` at CMake
configuration time to bundle `clang_rt.crtbegin.o`, `clang_rt.crtend.o`
and `libclang_rt.builtins.a` with LFortran. Architecture suffixes such as
`-x86_64` are accepted. The linker first checks `crt/` beside the LFortran
runtime libraries. It also searches `lib/lfortran/crt` and Clang resource
directories under the executable's prefix, `CONDA_PREFIX`, `PREFIX`, prefixes
on `PATH`, `/usr/local` and `/usr`. It uses a complete set from one directory
or falls back to the GCC toolchain. Default static links require GCC startup
files, static libc and an unwinder.

Use `--linker-crt=gcc` or `--linker-crt=compiler-rt` to select that runtime
explicitly with system C startup files. When searching prefixes for GCC or
Clang resource directories, the driver checks `CONDA_PREFIX`, `PREFIX`,
parents of absolute `bin` directories on `PATH`, `/usr/local`, `/usr`, and
finally the prefix of the installed `bin/lfortran` executable (following
symlinks). `--sysroot=<dir>` selects a target C runtime. The GCC libraries
are taken from the sysroot's own `usr/lib/gcc` or `lib/gcc`, or else from a
GCC installation beside it. These options require the built-in Linux ELF linker.

On macOS it links against
`libSystem` from the SDK in `SDKROOT` or the one `xcrun` selects, for the
release in `MACOSX_DEPLOYMENT_TARGET`. When that variable is unset, the
minimum is the macOS version implied by the target triple, which is the
version Apple clang uses by default. Object files record the same release,
so the link does not mix a newer object with an older executable. It does
not invoke clang or gcc for that link. `--linker` selects a different
linker: `lld` is the built-in one, and `clang` or `gcc` is an external
compiler driver (on macOS, `--linker=clang` uses Apple's clang and linker).
`--linker-path` and `LFORTRAN_LINKER` / `LFORTRAN_LINKER_PATH` apply to an
external driver. On macOS the built-in linker needs LLVM 15 or newer (the
first LLD that reads the dylibs Apple's linker writes); builds with older
LLVM keep Apple's clang.
Windows keeps `link.exe`. A build with MLIR (`-DWITH_MLIR=yes`)
also keeps the external linker: the MLIR libraries load `libLLVM.so`, and a
second static copy of LLVM in that process corrupts the heap.

Native LLVM OpenMP programs use Clang with LLVM's `libomp`. Pass `--openmp`
during both compilation and linking, and `--openmp-lib-dir=/path/to/lib`
when linking. The Pixi `llvm_omp` integration backend uses the selected
environment's `lib` directory.

## Temporary files

LFortran writes the intermediate files of an invocation (the objects of a
build from several source files, the C, C++ or Fortran code generated by
those backends, and the GPU kernel sources and objects of a link) into a
private directory, `lfortran-<host>-<pid>-XXXXXX`, that only you can read.
It is created, only when an intermediate file is needed, in the directory
named by the `TMPDIR` environment variable, or in `/tmp` when `TMPDIR` is
unset or empty (on Windows, in the directory returned by `GetTempPath`,
which follows `TMP` and `TEMP`):

```bash
TMPDIR=$HOME/tmp lfortran a.f90 b.f90 -o prog
```

The directory is removed with everything in it when the compiler finishes,
also after an error, and when it is ended by a signal that it can catch: an
interrupt (`Ctrl+C`, `Ctrl+\`, `SIGTERM`, `SIGHUP`, `SIGPIPE`), a crash
(`SIGSEGV`, `SIGBUS`, `SIGILL`, `SIGFPE`, `SIGABRT`) or a resource limit
(`SIGXCPU`, `SIGXFSZ`); on Windows, also when the console is closed or
`Ctrl+C` or `Ctrl+Break` is pressed. To inspect the intermediate files, use
`--save-temps`: the directory is kept and its path is printed to standard
error:

```console
$ lfortran --save-temps a.f90 b.f90 -o prog
lfortran: temporary files kept in /tmp/lfortran-node1-12345-a1B2c3
```

A compiler that is killed with `SIGKILL` (for example by a job scheduler or
the out-of-memory killer), or a machine that loses power, cannot remove the
directory. `lfortran --clean-temp` removes the directories in `TMPDIR` that
belong to you, were created on the same host, and whose compiler process no
longer exists, and prints each removed directory. Directories of compilers that are still running, of other
users and of other hosts are left alone.

## Differences from other compilers

GNU, Intel and LLVM Fortran use "standard" Fortran carriage control where the
first character of each output line controls a conceptual "line printer".  A
space " " means
single-space, a zero "0" means double-space and one "1" means form-feed
before printing.  This is obsolete and LFortran omits this unless
`--print-leading-space` is selected at compile-time.

LFortran does not currently expose arbitrary Clang options such as `-flto`.
Use `-O1`/`-O2`/`-O3`/`-Os` for portable, bounds-checked LLVM optimization, or `--fast` (`-Ofast`) and the target-selection options above for native optimization.

### Procedure values of internal procedures

An internal procedure that refers to variables of its host can be passed as
an actual argument, made the target of a procedure pointer, or passed to
`c_funloc`. GNU Fortran builds such a value on the stack at run time (a
trampoline), so its executables need an executable stack. LFortran instead
compiles a fixed number K of small procedures (thunks) for each such internal
procedure. A procedure value stays a plain code address, so it can be passed
to C and to code compiled by other compilers, and the stack stays
non-executable.

Each instance of the host that makes such a value holds one of its K thunks
until it returns. If more than K recursive instances of one host hold a
thunk at the same time, the program stops with an error that names the
option. Recompile with a larger `--internal-procedure-thunks=<K>` in that
case; Knuth's "man or boy" test with k = 10, for example, needs 384.

GNU extension declarations `real*8 xvalue` are accepted but deprecated. This
was never standard-conforming Fortran; it is an old IBM extension that predates Fortran-77.
