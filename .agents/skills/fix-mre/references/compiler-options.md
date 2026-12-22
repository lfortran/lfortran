# Naming LFortran compiler options

**One letter takes one dash (`-c`). Longer names take two (`--cpp`).**
This rule applies to every option on every command and subcommand.

## Decide whether to add an option

State the choice the user needs to make and show two commands whose results
should differ. A compiler bug needs a fix, not a switch to get the correct
behavior. Check the [driver](../../../../src/bin/lfortran_command_line_parser.cpp)
for an existing setting or a family that can take another value. Keep options
specific to a subcommand on that subcommand.

## Separate the option name from its argument

Count only the name. In `-Dname=XX`, `-Iinclude` and `-O3` the names are
`D`, `I` and `O`. Each letter identifies one operation. Its argument supplies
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
validation.

A **required** argument can start with a dash. In `-o --help=language`, the
second word is the output filename. Recognize options only in option position
and respect `--` as the end of options.

## Name the user's choice

Give each setting one canonical name. Use `--lower-kebab-case` for long
names. Keep familiar abbreviations such as `cpu`, `pic` and `asr`. Spell out
distinct words, as in `--code-model` and `--fixed-line-length`.

| What the user chooses | Spelling to teach | Example |
|---|---|---|
| An action | `--verb-object` | `--show-asr` |
| A reversible setting | `--name` and `--no-name` | `--implicit-typing` and `--no-implicit-typing` |
| One of several modes | `--name=value` | `--color=auto`, `--color=always`, `--color=never` |
| A number, path, or other required value | `--name=value` | `--fixed-line-length=132`, `--sysroot=/opt/sdk` |
| A useful command on its own, optionally narrowed | `--name` or `--name=selector` | `--help`, `--help=warnings` |

Start with a positive name. Give reversible settings a `--no-` form, not
actions or paths. Prefer one choice with named values over several mutually
exclusive switches. Keep the value out of the name.

### Target and linker examples

Use the shortest clear name for the main target. Add a prefix when it
distinguishes what is being configured: `--arch` selects the main target's
instruction set, while `--gpu-arch` selects the GPU's. Use help topics to
group related options rather than putting a category in every name.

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
warning, including those off by default. Neither includes style suggestions.
Use the same selectors for reporting and severity. For example:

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
- Reject incompatible modes. Preserve the order of inputs such as `-D` and
  `-U`, search paths, libraries and linker arguments. They are not scalar
  settings.

## Document and test the choice

Give each setting one help entry with its inverse when applicable. Keep the
[manual](../../../../doc/man/lfortran.md),
[usage guide](../../../../doc/src/usage.md) and
[completion](../../../../share/lfortran/lfortran-completion.bash) consistent.
Document the default, values and interactions. Test the observable result,
invalid input, operand boundaries and relevant combinations in both orders.
Successful parsing alone does not demonstrate support.
