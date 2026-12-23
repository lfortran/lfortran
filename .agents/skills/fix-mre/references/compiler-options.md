# Naming LFortran compiler options

**One letter takes one dash (`-c`). Longer names take two (`--cpp`).**
This rule applies to every user-facing option on every command and subcommand.
Every new or refactored CLI option MUST comply with the character limits,
morphological grammar, vocabulary table, negation rules, and `--help` layout
rules below.

## Decide whether to add an option

State the choice the user needs to make and show two commands whose results
should differ. A compiler bug needs a fix, not a switch to get the correct
behavior. Check the [driver](../../../../src/bin/lfortran_command_line_parser.cpp)
for an existing setting or a family that can take another value. Keep options
specific to a subcommand on that subcommand.

## Hard character and `--help` column limits

To preserve a clean 28-character left pane in `--help` (`2`-space indent +
up to `24`-char label + `2`-space gutter = `28` columns), leaving **52 columns**
for crisp single-line descriptions on an 80-column terminal:

1. **Base boolean flags:** **`<= 24` characters** (including `--`, excluding
   any `no-` negation prefix). Sweet spot for common flags: `6–20` characters,
   at most 3 words (e.g., `--fast`, `--infer`, `--show-asr`, `--realloc-lhs-arrays`).
   Negation (`--no-<flag>`) adds 3 characters on the CLI (`<= 27`) while only
   the positive base form (`<= 24`) is printed in `--help`.
2. **Value-taking options (`add_option`):** **`<= 18` characters** (including
   `--`) for new options, so appending a type label like ` TEXT` (+5) or
   ` INT` (+4) stays `<= 23` characters. Use concise, meaningful type labels
   (`N`, `DIR`, `ARG`, `MODE`, `LIST`, `W`) when needed so the rendered label
   always fits.
3. **Rendered `--help` left-column label:** **`<= 24` characters** (excluding
   the 2-space indent and 2-space gutter), so every option fits inside the
   28-column left pane without forcing the description onto a second line.
4. **Single-line `--help` description:** **`<= 52` characters**, so every
   option renders on a single line in an 80-column terminal.

These limits and the banned-prefix / banned-word rules below are enforced by
unit tests over `app.get_options()` in `src/tests/test_emscripten_options.cpp`.

## Morphological grammar: actions take verbs, states take nouns

Never mix verbs and nouns arbitrarily. Every CLI flag falls into one of two
grammatical categories:

### Category A: Action, query, and pipeline flags -> `--<verb>-<object>[-<format>]`

Flags that trigger an immediate query, print an intermediate representation and
exit, dump pass files, or execute a verification/cleanup step **MUST start with
an imperative root verb**:

- **`--show-<what>[-<fmt>]`**: Print an IR, formatted source, or compiler query
  to `stdout` and exit.
  - **NEVER** use `--print-*`, `--list-*`, or `--display-*` for compiler
    queries; `--show-*` is the single universal query prefix (e.g.,
    `--show-asr`, `--show-llvm`, `--show-gpu-kernel`, `--show-targets`,
    `--show-c-include-dir`).
  - Omit redundant `-source` or `-code` suffixes on `--show-*` flags.
- **`--dump-<what>[-<fmt>]`**: Write multi-file or per-pass intermediate
  artifacts to disk during compilation (e.g., `--dump-passes`,
  `--dump-passes-f90`). Omit filler `all-`.
- **`--verify-<what>`**: Run internal invariant checks during compilation
  (e.g., `--verify-asr`, `--verify-passes`). Omit filler `all-`.
- **`--save-<what>` / `--clean-<what>` / `--skip-<what>` / `--lookup-<what>`**:
  Specific pipeline actions (e.g., `--save-temps`, `--clean-temps`,
  `--skip-pass`, `--lookup-name`).

### Category B: Mode, semantics, and codegen toggles -> `--[<subsystem>-]<modifier>-<head-noun>`

Flags that configure language semantics, dialect rules, runtime checks,
diagnostics, or code generation (any boolean state toggle) **MUST be a
verb-free noun phrase**:

- **Ban filler leading verbs and prepositions:** Never start a state/feature
  flag with `use-`, `allow-`, `enable-`, `disable-`, `apply-`, `with-`,
  `generate-`, `print-`, `list-`, or `do-`. Presence of `--<feature>` already
  means "enable/use/allow `<feature>`".
  - *Bad:* `--use-loop-variable-after-loop`, `--gpu-allow-cpu-fallback`,
    `--with-intrinsic-mods`, `--apply-fortran-mangling`, `--print-leading-space`.
  - *Good:* `--loop-var-after-loop`, `--gpu-cpu-fallback`, `--intrinsic-mods`,
    `--mangle=fortran`, `--leading-space`.

## Word forms, order, namespaces, and singular vs. plural

### Word forms (gerund `-ing` vs. root nouns vs. `-ation`)

1. **Use `-ing` for ongoing semantic policies/modes** where the compiler
   permits a broad language behavior across the program (`--implicit-typing`,
   `--implicit-arg-casting`, `--logical-casting`).
2. **Use short root nouns (`check`, `realloc`, `init`) for discrete
   codegen/runtime mechanisms** or established industry flag idioms
   (`--bounds-check`, `--strict-bounds-check`, `--realloc-lhs-arrays`).
3. **Keep `-ation` ONLY for established textbook compounds that fit `<= 24`
   chars:** `--separate-compilation` (22 chars), `--continue-compilation` (22
   chars). Only trim `-ing` or `-ation` for length if a flag would otherwise
   breach the 24-character cap.

### Word order, namespaces, limits, and paths

Follow the 3-slot template: `--<subsystem-or-verb>-<core-subject>[-<qualifier-or-format>]`.

1. **Subsystem prefix first:** Place the subsystem prefix (`gpu`, `openmp`,
   `coarray`, `wasm`, `error`, `implicit`, `fixed-form`) first so related
   options group together in `--help` (e.g., `--gpu`, `--gpu-compiler`,
   `--gpu-cpu-fallback`, `--gpu-arch`; `--implicit-typing`,
   `--implicit-interface`, `--implicit-arg-casting`). Use the shortest clear name
   for the main target (`--arch`, `--cpu`, `--tune`) and add a prefix when
   distinguishing another target (`--gpu-arch`).
   *(Exceptions: `--show-gpu-kernel` starts with `--show-` as a stop-early
   query; `--realloc-lhs-arrays` preserves standard Fortran `-frealloc-lhs` phrasing.)*
2. **Numeric caps (`INT`) start with `--max-`:** Never name an integer limit
   like a boolean toggle (e.g., `--max-proc-thunks INT`, not
   `--internal-procedure-thunks INT`).
3. **Directory options (`TEXT`) end with `-dir`:** e.g., `--openmp-lib-dir`,
   `--coarray-lib-dir`, `--runtime-lib-dir`.
4. **3-flag cluster escape hatch:** Whenever a subsystem accumulates 3 or more
   boolean variations (e.g., symbol mangling or FPE traps), collapse them into
   a single comma-separated value option (`--mangle=mod,global,underscore`,
   `--fpe-trap=invalid,zero`) rather than minting many flat boolean flags.

### Singular vs. plural

- **Boolean toggles over countable items/events -> Plural:** `--warnings`,
  `--style-suggestions`, `--save-temps`, `--clean-temps`, `--stack-arrays`,
  `--intrinsic-mods`, `--legacy-array-sections`, `--dump-passes`,
  `--verify-passes`, `--show-targets`, `--show-tokens`, `--member-names`.
- **Value-taking options or mass concepts -> Singular:** `--pass`,
  `--skip-pass`, `--target`, `--backend`, `--std`, `--error-format`,
  `--bounds-check`, `--implicit-arg-casting`.

## Canonical vocabulary and abbreviations

Never mix abbreviated and spelled-out forms of the same word across flags.
Always abbreviate the tokens below, and **spell out all other words in full**:

| Canonical token | Banned full/variant form | Example |
|---|---|---|
| `arg` | `argument` | `--implicit-arg-casting`, `--linker-arg` |
| `var` | `variable` | `--loop-var-after-loop` |
| `proc` | `procedure` | `--max-proc-thunks` |
| `mod` / `mods` | `module` / `modules` | `--intrinsic-mods`, `--mangle=mod` |
| `lib` | `library` | `--openmp-lib-dir`, `--coarray-lib-dir` |
| `dir` | `directory` | `--openmp-lib-dir`, `--show-c-include-dir` |
| `loc` | `location` | `--loc` / `--no-loc` |
| `temp` / `temps` | `temporary` / `temporaries` | `--save-temps`, `--clean-temps` |
| `f90` *(format suffix)* | `fortran` *(as IR/dump suffix)* | `--show-ast-f90`, `--dump-passes-f90` |
| `lhs` / `rhs` | `left-hand-side` / `right-hand-side` | `--realloc-lhs-arrays` |
| `ast`, `asr`, `ir`, `cfg`, `gpu`, `cpu`, `cpp`, `c`, `wat`, `wasm`, `llvm`, `mlir` | Spelled-out equivalents | `--show-asr`, `--gpu-cpu-fallback` |

*(Spell out in full: `implicit`, `bounds`, `check`, `casting`, `infer`, `indent`,
`color`, `target`, `pass`, `kernel`, `fallback`, `separate`, `legacy`, `array`,
`stack`, `warnings`, `error`, `banner`, `style`, `member`, `names`, `leading`,
`space`.)*

## Separate the option name from its argument

Count only the name. In `-Dname=XX`, `-Iinclude`, and `-O3` the names are
`D`, `I`, and `O`. Each letter identifies one operation. Its argument supplies
data for that operation, not the name of another feature. Use a short name
when a single letter is clear. Both `-h` and `--help` follow the rule.

| Argument | Examples |
|---|---|
| None | `-c`, `--cpp` |
| Required, short option | `-O1` or `-O 1`, `-Iinclude` or `-I include` |
| Required, long option | `--color=auto` or `--color auto` |
| Optional, attached only | `--help` or `--help=warnings` |

Specify how many arguments an option takes, then validate their values.
Never guess from a file extension. Each `-O` requires exactly one level:
`0`, `1`, `2`, `3`, `s`, or `fast`. Omit `-O` (or pass `-O0`) to keep the
default. If `-O` is the last word, report a missing argument. Both
`-O file.f90` and `-Ofile.f90` supply `file.f90` as the level and fail
validation. Prefer `--fast` (and `--no-fast-math` / `--fast-safe`) over `-O`
in help and documentation; `-O` exists mainly for build-tool compatibility.

A **required** argument can start with a dash. In `-o --help=language`, the
second word is the output filename. Recognize options only in option position
and respect `--` as the end of options.

## Boolean negation policy (`--no-*` everywhere)

1. **Universal `--no-` prefix:** Every boolean toggle MUST use `--no-<flag>`
   for negation. **NEVER** use `--disable-*`, `--without-*`, or standalone
   inverse names.
2. **Register positive base + inverse together:** Register every boolean state
   flag with both positive and negative forms (`--flag,!--no-flag` in CLI11),
   regardless of whether the default is `true` or `false`. This allows users
   and build scripts (`fpm`, `CMake`) to override flags left-to-right (e.g.,
   `--fast --no-fast`, `--std=f23 --no-realloc-lhs-arrays`, `--bounds-check
   --no-bounds-check`).
3. **Single-line `--help` rendering:** Display only the positive base flag
   (`--<flag>`, `<= 24` chars) in the `--help` left column, noting
   `(default: on)` in the description when a flag defaults to `true`, plus a
   global footer note in `--help`:
   `Note: Boolean and warning flags accept --no-<flag> to negate (e.g., --no-bounds-check).`

### Target and linker examples

| Option | Meaning |
|---|---|
| `--target=x86_64-unknown-linux-gnu` | Select the target triple. |
| `--arch=native` | Select the instruction set. |
| `--cpu=native` | Select a CPU's instruction set and tuning. |
| `--tune=native` | Tune for a CPU without changing the instruction set. |
| `--code-model=medium` | Select the addressing assumptions for code and data. |
| `--pic` | Generate position-independent code. |
| `--pie` | Generate code suitable for a position-independent executable, without selecting the link mode. |
| `--linker-arg=-rpath --linker-arg=/opt/lib` | Pass one argument at a time to the linker, in order. |

## Warnings are named options too

Give a new warning a stable lower-kebab-case name describing the problem, such
as `implicit-save`. Add that name to the warning list, not a new top-level
switch. Show the controlling option in the diagnostic. List names, groups,
membership and defaults in `--help=warnings`. Reject empty or unknown selectors
even in a negative option.

| Intent | Enable | Disable |
|---|---|---|
| Default set or silence | `--warnings` | `--no-warnings` |
| A group | `--warnings=extra` | `--no-warnings=extra` |
| One warning | `--warnings=implicit-save` | `--no-warnings=implicit-save` |
| Treat warnings as errors | `--warnings-as-errors` | `--no-warnings-as-errors` |
| Treat one warning as an error | `--warnings-as-errors=implicit-save` | `--no-warnings-as-errors=implicit-save` |

`--warnings` restores the default set. `--warnings=all` requests every
warning, including those off by default. Neither includes style suggestions
(`--style-suggestions` / `--no-style-suggestions`). Use the same selectors for
reporting and severity. For example:

```console
lfortran --warnings-as-errors --no-warnings-as-errors=implicit-save x.f90
```

An enabled `implicit-save` still appears as a warning. Other enabled warnings
are errors. To silence that warning instead, use `--no-warnings=implicit-save`.
Never suppress a language error or promote a style suggestion through these
options.

## Make combinations predictable

- A preset supplies defaults. An explicit setting wins in either order:
  `--std=f23 --no-implicit-typing` changes only implicit typing within that
  preset. Keep an unspecified setting distinct from an explicit `no`.
- For warnings, a name beats a group, and a group beats the global setting.
  For example, `--no-warnings --warnings=implicit-save` requests just that
  warning. Repeat the option for different selectors.
- At equal specificity, validate every occurrence, then use the last explicit
  value for the same setting, including opposite booleans.
- Reject incompatible modes (`--fast` + `--fast-safe`, `--infer` + `--std`,
  `--static` + `--shared`). Preserve the order of inputs such as `-D` and
  `-U`, search paths, libraries, and linker arguments.

## Deprecation aliases

When renaming an existing shipped option:

- Keep the old spelling working via a hidden option (`->group("")`) so it does
  **not** clutter `--help`, and route it through `add_deprecated_use(...)` so
  it respects `--warnings=deprecated-option`, `--no-warnings=deprecated-option`,
  and `--warnings-as-errors=deprecated-option`.
- Use `default_enabled = false` (quiet by default) for options widely emitted
  by external build systems or user scripts (`fpm`, `CMake`, `Spack`, `LAPACK`,
  CI scripts) so builds do not break abruptly; use `default_enabled = true`
  (warns by default) for internal, debugging, or rarely scripted options.
- Document every deprecated alias—its canonical replacement and whether it
  warns by default or is quiet—in `src/bin/lfortran_option_docs.cpp` (which
  generates [doc/src/options.md](../../../../doc/src/options.md) and
  [doc/man/lfortran.md](../../../../doc/man/lfortran.md)).

## Document and test the choice

Give each setting one help entry (`<= 52` chars) on its positive base name and
a full long description (1+ paragraphs with defaults, interactions, and
examples) in `src/bin/lfortran_option_docs.cpp`. Run
`python3 ci/generate_cli_docs.py` to regenerate
[doc/man/lfortran.md](../../../../doc/man/lfortran.md) and
[doc/src/options.md](../../../../doc/src/options.md) from the C++ source of
truth, and keep [completion](../../../../share/lfortran/lfortran-completion.bash)
consistent. Verify with `python3 ci/generate_cli_docs.py --check`. Test the
observable result, invalid input, operand boundaries, and relevant combinations
in both orders. Successful parsing alone does not demonstrate support.
