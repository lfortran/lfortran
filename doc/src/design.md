# LFortran Design

The native prompt and optional Xeus kernel share an
[interactive evaluation and runtime input API](interactive_evaluation.md).

## High Level Overview

LFortran is structured around two independent modules, AST and ASR, both of
which are standalone (completely independent of the rest of LFortran) and users
are encouraged to use them independently for other applications and build tools
on top:

* Abstract Syntax Tree (AST), module `lfortran.ast`: Represents any Fortran
  source code, strictly based on syntax, no semantic is included. The AST
  module can convert itself to Fortran source code.

* Abstract Semantic Representation (ASR), module `lfortran.asr`: Represents a valid
  Fortran source code, all semantic is included. Invalid Fortran code is not
  allowed (an error will be given). The ASR module can convert itself to an
  AST.

The LFortran compiler is then composed of the following independent stages:

* Parsing: converts Fortran source code to an AST
* Semantic: converts an AST to an ASR
* High level optimizations: optimize ASR to a possibly faster/simpler ASR
  (things like inlining functions, eliminating redundant expressions or
  statements, etc.)
* LLVM IR code generation and lower level optimizations: converts an ASR to an
  LLVM IR. This stage also does all other optimizations that do not produce an
  ASR, but still make sense to do before passing to LLVM IR.
* Machine code generation: LLVM then does all its optimizations and generates
  machine code (such as a binary executable, a library, an object file, or it
  is loaded and executed using JIT as part of the interactive LFortran session
  or in a Jupyter kernel).

The `function_result_scope` ASR pass also gives a statement scope to scalar
constructor temporaries assigned to allocatable targets when the type has
only numeric/logical components, owns allocatable array storage, and has no
final subroutines (including inherited ones). The existing BLOCK lifetime
initializes their component descriptors only when the constructor executes
and releases their private storage after the assignment. Descriptor layout
and ownership are unchanged. Types with pointers, nested derived components
or user finalization keep their existing lifetime.

LFortran is structured as a library, and so one can for example use the parser
to obtain an AST and do something with it, or one can then use the semantic
analyzer to obtain ASR and do something with it. One can generate the ASR
directly (e.g., from SymPy) and then either convert to AST and to a Fortran
source code, or use LFortran to compile it to machine code directly. In other
words, one can use LFortran to easily convert between the three equivalent
representations:

* Fortran source code
* Abstract Syntax Tree (AST)
* Abstract Semantic Representation (ASR)

They are all equivalent in the following sense:

* Any ASR can always be converted to an equivalent AST
* Any AST can always be converted to an equivalent Fortran source code
* Any Fortran source code can always be either converted to an equivalent AST
  or one gets a syntax error
* Any AST can always be either converted to an equivalent ASR or one gets a
  semantic error

So when a conversion can be done, they are equivalent, and the conversion can
always be done unless the code is invalid.

## ASR Design Details

The ASR is designed to have the following features:

* ASR is still semantically equivalent to the original Fortran code (it did not
  lose any semantic information). ASR can be converted to AST, and AST to
  Fortran source code which is functionally equivalent to the original.

* ASR is as simple as possible: it does not contain any information that could
  not be inferred from ASR.

* The ASR C++ classes (down the road) are designed similarly to SymEngine: they
  are constructed once and after that they are immutable. The constructor
  checks in Debug more that all the requirements are met (e.g., that all
  Variables in a Function have a dummy argument set, that explicit-shape arrays
  are not allocatable and all other Fortran requirements to make it a valid
  code), but in Release mode it quickly constructs the class without checks.
  Then there are builder classes that construct the ASR C++ classes to meet
  requirements (checked in Debug mode) and the builder gives an error message
  if a code is not a valid Fortran code, and if it doesn't give an error
  message, then the ASR C++ classes are constructed correctly. Thus by
  construction, the ASR classes always contain valid Fortran code and the rest
  of LFortran can depend on it.

## C++ procedure arguments

The C++ backend represents source-ABI procedure dummies as callable template
parameters. Actual procedures are wrapped in generic lambdas so that array
descriptor templates are specialized when the callback is invoked. Each array
dummy has its own template parameter: equal element kind and rank do not imply
equal descriptor types or extents. This is a C++ representation choice; the
Fortran interface and argument conversion remain determined by ASR.

## Compilation Modes

We support two compilation modes:

1. Monolithic Compilation Mode: The standard compilation mode. 
In this mode, LFortran produces empty object files (`.o` files) with `-c` flag (the only reason to produce those is to satisfy existing build systems that typically expect `.o` files to be created). The object code is generated only when main program is encountered: all modules are loaded from `.mod` files and everything compiled and linked at once. When a module is compiled, only a `.mod` file is generated with full code. For files with global procedures, LFortran identifies those automatically and sets `generate_code_for_global_procedures` compiler option to `true` (not exposed to user), which then generates object code only for global procedures and for the modules defined in the same file (you must thus link these generated `.o` object files with the main program), and rest of the modules are serialized to `.mod` files which do not contain global procedure. The `.mod` files of the modules defined in such a file record that their code is in its object file (`host_only_object`), so the main program does not generate it again. Such an object file also defines a copy, with weak linkage, of every module that its global procedures or modules use and that no other object file is known to define, such as a module compiled from a file of its own: the main program's object file has an ordinary definition if the main program uses the module itself, and otherwise nothing else defines it. A copy keeps only the procedures that its object file calls. Every global procedure of such a file runs on entry the initializers of the modules it uses, directly or through other modules, that its object file or the object file of another such file defines (once, however many procedures and programs run them), as the main program may not use them.
Submodules are the other exception: the object file of a file that contains a submodule (and no main program) has the code of that submodule, its separate module procedures and its own variables and procedures, and nothing else of the modules it uses; you must thus link it with the main program as well. A program, or any other file, that loads a submodule from its `.smod` file only declares what the submodule defines. The code of a submodule is therefore in the object file of its own source, so that the program can be compiled before or after the submodule, and recompiling only a changed submodule and linking again runs its new code. That object file also initializes the submodule's own variables, which the program's object file may not know about: a startup constructor sets up the components of its derived type variables, and every procedure of the submodule runs the submodule's initializer (once), which makes the associations and assignments of its declaration initializers, after those of its ancestor submodules. The parent module and the modules it uses are still emitted with the main program, which keeps all of their procedures and gives their variables external linkage, as the submodule's object file refers to them. A module that a submodule uses and its ancestors do not (directly or through other modules, such as a random number module used only by the submodule that implements a procedure) is emitted in the submodule's object file instead, because a program compiled before the submodule cannot know about it and one not recompiled since may have an old copy of it. That copy has weak linkage: the object files of other submodules that use the module have copies too, and the program's object file has an ordinary definition if the program uses the module itself, so the linker keeps one copy of each procedure and variable, and every object file calls and accesses that one. A program, or any other file, that loads a submodule from its `.smod` file only declares the modules that only such submodules use, except intrinsic modules. The submodule's initializer, which every procedure of the submodule runs on entry, first runs the initializers of those modules (once, however many submodules and programs run them; under `--fast` too). Modules with coarrays are not emitted in a submodule's object file, as every image must allocate their coarrays at start up.

2. Separate Compilation Mode: This mode is enabled with `--separate-compilation` flag. In this mode, LFortran generates full code for each file into object files (`.o` files) with full symbol information. This
is usually the default mode used by most other Fortran compilers. We create object code, and we still create `.mod` files for modules and they contain everything just like for direct mode but when any `.mod` file is loaded, we change all symbols to `ExternalUndefined` ABI. We don't change the ABI for `bind(c)` (since those are undefined already in object code, the user is responsible to provide an implementation at link time).

Note: **_If you enable separate compilation mode, you have to enable it for all the files._**

### Descriptor entry wrappers

The array-by-data pass can make a retained descriptor-ABI subroutine an entry
wrapper for its existing data-ABI specialization. The exported signature and
type-bound procedure/vtable references still name the original descriptor entry,
including across separately compiled modules. The normal call conversion handles
runtime contiguity and copies strided inputs while preserving bounds and extents.
Only required, ordinary numeric assumed-shape `intent(in)` arrays qualify;
pointer, allocatable, TARGET, VOLATILE, ASYNCHRONOUS and coarray dummies do not.
Scalar arguments must be numeric or derived-type receivers. In particular,
logical presence flags introduced by optional-argument lowering exclude an entry.
Procedures with saved local state, contained procedures, observable array
addresses/contiguity, or forwarding of an input descriptor are left unchanged.
Unused automatic locals are removed from the wrapper, but declarations needed
by its signature remain.

## Repeated Pure Array Calls

With `--fast`, the array-temporary ASR pass can reuse a pure real-array
function result within one ordinary arithmetic assignment. Calls must have
the same procedure, receiver, and variable actuals; aliased, volatile,
asynchronous, coarray, and unsafe dummy arguments are excluded. The pass
uses the normal temporary allocation and call preparation paths, and does
not reuse results across statements or hoist conditional evaluations.
OpenMP, coarray, Metal, and CUDA modes disable this optimization because a
pure procedure can still read nonlocal state.

## LLVM Alias Information

With `--fast`, the LLVM backend uses Fortran dummy-argument restrictions to
mark eligible parameters `noalias`. It also distinguishes array data from
compiler-managed descriptors and struct pointer fields using TBAA. Numeric
and logical elements share one data class, so this metadata does not claim
that two data arrays cannot overlap. `--fast-safe` runs the same
optimizations and does not add this metadata, `nsw` on signed arithmetic, or
fast-math `nnan`/`ninf`.

For direct component accesses through nonpointer, non-TARGET CLASS variables,
ASR storage facts distinguish inline numeric/logical components from elements
of numeric/logical allocatable array components. These are sibling subclasses
of data: allocated payload cannot overlap inline object storage, but generic
pointer-array data remains their parent and may alias either. Scalar
allocatable payloads, pointer members, nested component receivers, ordinary
TYPE receivers, and byte/character accesses receive no new classification.
VOLATILE, ASYNCHRONOUS (including scoped declarations), and coarray receivers
or members are excluded. The backend records the component provenance while
lowering ASR, before LLVM addresses lose it; it does not infer ownership from
LLVM types.

Lowered function results retain the explicit `ResultArgument` storage role;
the backend does not infer that role from dummy position or type. A C_PTR
passed as a C address is not a restricted Fortran object's address and is
not annotated `noalias`. Scoped ASYNCHRONOUS/VOLATILE redeclarations are
represented by `ScopedVariableAttribute`, referring to the canonical
host/use-associated variable without changing its declaration. Such regions
also exclude the variable from whole-procedure alias promises and dead
whole-array store elimination.

The data class also includes the elements of numeric and logical
explicit-shape and assumed-size dummy arguments, TARGET ones too: a TARGET
dummy argument is the one kind of dummy argument that is not `noalias`, and
without the data class a store to its elements would force a loop to reload the
descriptors of the allocatable arrays it reads, and keep it from vectorizing.
The slots (module globals, local variables, and dummy arguments) that hold the
pointer to the descriptor or storage of an allocatable or pointer array or
derived-type struct are descriptor memory.

The data class includes owned local automatic and fixed-size arrays, but not
raw local storage associated through EQUIVALENCE or COMMON, saved storage, or
storage whose address is taken with C_LOC. Raw local VOLATILE, ASYNCHRONOUS,
and coarray storage is excluded too. Ambiguous accesses, byte accesses, and
memory-copy intrinsics remain untagged. Fresh `_lfortran_malloc_alloc` results
are `noalias`; reallocations are not. These optimizer hints are disabled in
default mode and for OpenMP, coarray, and GPU offload configurations.

## COMMON Blocks

A COMMON block is storage that every scoping unit declaring it shares, while
each unit gives it a layout of its own. The ASR keeps that layout with the
unit: a scoping unit that declares a block owns a `CommonBlock` symbol, its
view of the block, which lists the unit's own variables in order (`members`)
and places the variables that EQUIVALENCE connects to the block
(`associations`). In interactive use, a block declared at the top level has
its view in the global scope. Each of those variables points back to the view through
`Variable.common_block`, and a `Var` refers to it like to any other variable.
A module variable in a COMMON block is an ordinary module variable for the
units that use the module: it is imported through an `ExternalSymbol`, and its
view is stored in the module file together with it.

Views are connected only through `link_name`, the global symbol of the
storage, which is the same in every view of a block. Nothing matches the
variables of two views by name. The views in the ASR are the only persistent
record of a block: the frontend makes up no module, derived type or module file
for it, and keeps no side table of layouts across scoping units. A backend
derives the layout of each `link_name` locally while it emits a translation
unit: it combines the views of one `link_name` into a single definition and
addresses every variable at the position its own view gives it. On targets with
common symbols, the linker combines the definitions of different object files.
The LLVM WebAssembly target has no common symbols and no way to size a block
at run time, so it supports a program lowered as one translation unit:
definitions of one block in separate objects conflict at link time.

The `role` of a view says what its definition is. A view whose variables have
initializers is `Initialized`, even if every value is zero. These are the views
of a `BlockData` unit: the unit has no statements, and its DATA values are the
initializers of its own variables, so its object file defines the storage with
those values, in both compilation modes. A view without initial values is
`Tentative`, or `External` when the storage is defined elsewhere: by the
object file of a module read from its module file, or by an earlier
interactive cell, after which the block cannot grow or be given initial
values. See [CommonBlock](asr/asr_nodes/symbol_nodes/CommonBlock.md).

## Host Association

An internal procedure reaches the variables of its host by host association:
it uses the same storage as the instance of the host that invoked it, not a
copy (F2018 19.5.1.4). A recursive host has one instance per active call, so
that storage cannot be a global variable. The ASR that the frontend produces
keeps the internal procedure nested in its host, and its `Var`s refer directly
to the variables of the host.

The `nested_vars` pass lowers this into ASR that every backend can emit
without knowing about nesting. Every instance of a host gets a *frame*: a
local variable of a derived type declared in the host, with one member per
host variable that its internal procedures use. A member of
[Reference](asr/asr_nodes/type_nodes/Reference.md) type holds the address of
the host variable, which the host stores with
[BindReference](asr/asr_nodes/statement_nodes/BindReference.md) at the start
of its body. Nothing is copied, so allocation status, bounds, dynamic type,
`target` identity and storage association are those of the host variable. An
internal procedure gets the frame as its last dummy argument, and in it every
host variable is replaced by a variable of `HostAssociated`
[storage](asr/asr_nodes/enum_nodes/storage_type.md): an alias with the type of
the host variable, bound on entry to the variable that its `symbolic_value`
designates through the frame. Such a variable has no storage of its own
(`ASRUtils::has_own_storage`), so it is never allocated, initialized,
finalized or deallocated by the internal procedure.

A non-allocatable, non-pointer array or character variable, whose
representation the host fixes at run time, and a dummy procedure are reached
through a pointer *view*: a local pointer of the host, associated with the
variable at the start of its body, which the member then refers to. Named
constants of the host are copied into the internal procedure. An internal
procedure of an internal procedure (an extension) reaches the variables of
the outer host through the aliases of the procedure it is nested in, whose
own frame refers to them; the pass processes the hosts from the outside in.
Calls between the internal procedures of a host pass on the frame dummy.

A procedure value of an internal procedure that needs the frame (an actual
argument, a pointer target, the interface of a procedure variable, the
callback of a defined output procedure) cannot pass it. It names instead a
*thunk*: a procedure of the host with the interface of the internal
procedure, which calls it with the frame that the host's *frame slot*, a
`Save` pointer of the host, points to. A statement that makes a procedure
value points the slot at the frame of its instance first, and every instance
of the host saves the slot when it starts and restores it before it returns.
So a procedure value reaches the instance that made it, unless a newer
instance of the same host has made a procedure value since and is still
active; values that carry their frame would be exact in that case too. A
call in an interface body to a procedure of the host that reads one of its
variables for a bound or a length (`import :: n`) uses a thunk the same way.
The thunks and the procedures that make procedure values read the slot
directly, so a backend must resolve a saved variable of the host there
(`ASRUtils::is_frame_slot`).

The ASR after this pass is not valid Fortran: a member of Reference type and
a HostAssociated variable have no Fortran syntax, and
`--show-fortran` prints them as `reference`, `host_associated` and
`bind_reference(...)`.

## Notes:

Information that is lost when parsing source to AST:
whitespace, multiline/single line if statement distinction, case sensitivity of keywords.

Information that is lost when going from AST to ASR:
detailed syntax how variables were defined and the order of type attributes (whether array dimension is using the `dimension` attribute, or parentheses at the variable; or how many variables there are per declaration line or their order), as ASR only represents the aggregated type information in the symbol table.

ASR is the simplest way to generate Fortran code, as one does not
have to worry about the detailed syntax (as in AST) about how and where
things are declared. One specifies the symbol table for a module, then for
each symbol (functions, global variables, types, ...) one specifies the local
variables and if this is an interface then one needs to specify where one can
find an implementation, otherwise a body is supplied with statements, those
nodes are almost the same as in AST, except that each variable is just a
reference to a symbol in the symbol table (so by construction one cannot have
undefined variables). The symbol table for each node such as Function or Module
also references its parent (for example a function references a module,
a module references the global scope).

The ASR can be directly converted to an AST without gathering any other
information. And the AST directly to Fortran source code.

The ASR is always representing a semantically valid Fortran code.  This is
enforced by checks in the ASR C++ constructors (in Debug build).
When an ASR is used, one can assume it is valid.

## Conditional Expressions and Conditional Arguments

A conditional expression (F2023 10.1.2.3), `( cond ? a : b )`, is an ordinary
expression and becomes the `ConditionalExpr` AST node. A conditional argument
(15.5.1) has the same syntax but appears in an actual argument position, where
it selects the actual argument itself rather than a value: a consequent that is
a variable stays definable, and a consequent of `.NIL.` (6.2.1) means the dummy
argument is not present.

Only the context tells the two apart (C1535), so the parser does not. `.NIL.` is
a token of its own (6.2.1) rather than a named constant or a defined operator,
matched ahead of the defined-operator rule in the tokenizer, and a single
`cond_consequent` production — an expression, a variable or `.NIL.` — is shared
by both places a conditional expression is parsed. `.NIL.` therefore reaches the
AST as the `Nil` expression node from any consequent position.

The semantic layer then rejects `Nil` wherever a value is required, and expands a
conditional argument by duplicating the procedure reference into the arms of a
selection, one copy per consequent, so that every copy is an ordinary reference
that the existing argument checks apply to.

## Fortran 2008

Fortran 2008 [standard](https://j3-fortran.org/doc/year/10/10-007.pdf) chapter
2 "Fortran concepts" specifies that Fortran code is a collection of _program
units_ (either all in one file, or in separate files), where each _program
unit_ is one of:

* main program
* module or submodule
* function or subroutine

Note: It can also be a _block data_ program unit, that is used to provide
initial values for data objects in named _common blocks_, but we do not
recommend the use of _common blocks_ (use modules instead).

## LFortran Extension

We extend the Fortran language by introducing a _global scope_, which is not
only the list of _program units_ (as in F2008) but can also include statements,
declarations, use statements and expressions. We define _global scope_ as a
collection of the following items:

* main program
* module or submodule
* function or subroutine
* use statement
* declaration
* statement
* expression

In addition, if a variable is not defined in an assignment statement (such as
`x = 5+3`) then the type of the variable is inferred from the right hand side
(e.g., `x` in `x = 5+3` would be of type `integer`, and `y` in `y = 5._dp`
would be of type `real(dp)`). This rule only applies at the top level of
_global scope_. Types must be fully specified inside main programs, modules,
functions and subroutines, just like in F2008.

The _global scope_ has its own symbol table. The main program and
module/submodule do not see any symbols from this symbol table. But functions,
subroutines, statements and expressions at the top level of _global scope_ use
and operate on this symbol table.

The _global scope_ has the following symbols predefined in the symbol table:

* the usual standard set of Fortran functions (such as `size`,
  `sin`, `cos`, ...)
* the `dp` double precision symbol, so that one can use `5._dp` for double
  precision.

Each item in the _global scope_ is interpreted as follows: main program is
compiled into an executable with the same name and executed; modules,
functions and subroutines are compiled and loaded; use statement and
declaration adds those symbols with the proper type into the _global scope_
symbol table, but do not generate any code; statement is wrapped into an
anonymous subroutine with no arguments, compiled, loaded and executed;
expression is wrapped into an anonymous function with no arguments returning
the expression, compiled, loaded, executed and the return value is returned
to the user.

The _global scope_ is always interpreted, item by item, per the previous
paragraph. It is meant to allow interactive usage, experimentations and
writing simple scripts. Code in _global scope_ must be interpreted using
`lfortran`. For more complex (production) code it is recommended to turn it
into modules and programs (by wrapping loose statements into subroutines or
functions and by adding type declarations) and compile it with `lfortran` or
any other Fortran compiler.

Here are some examples of valid code in _global scope_:

### Example 1

```fortran
a = 5
print *, a
```

### Example 2

```fortran
a = 5

subroutine p()
print *, a
end subroutine

call p()
```

### Example 3

```fortran
module a
implicit none
integer :: i
end module

use a, only: i
i = 5
```

### Example 4

```fortran
x = [1, 2, 3]
y = [1, 2, 1]
call plot(x, y, "o-")
```

## Design Considerations

The LFortran extension of Fortran was chosen in a way so as to minimize the
number of changes. In particular, only the top level of the _global scope_
has relaxed some of the Fortran rules (such as making specifying types
optional) so as to allow simple and quick interactive usage, but inside
functions, subroutines, modules or programs this relaxation does not apply.

The number of changes were kept to minimum in order to make it
straightforward to turn code at _global scope_ into standard compliant
Fortran code using programs and modules, so that it can be compiled by any
Fortran compiler.
