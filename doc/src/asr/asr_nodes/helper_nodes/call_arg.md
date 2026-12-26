# call_arg

One actual argument of a call.

## Declaration

### Syntax

```text
call_arg = (expr? value, bool by_reference)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `value` | the argument, or `nil` when an optional argument is absent. |
| `by_reference` | `true` when the argument is passed by reference: the dummy argument *is* the caller's variable. `false` when it is passed by value: the dummy argument has its own copy. |

### Return values

None.

## Description

An argument list always has one **call_arg** per dummy argument, in the
procedure's order: keyword arguments are reordered by the frontend and an
absent optional argument is a `nil` value. A backend therefore never has to
match actual arguments to dummies itself.

### By reference or by value

`by_reference` answers one question: is the dummy argument the caller's
variable, or does it have its own copy?

```fortran
module m
    integer :: x = 1
contains
    subroutine f(a)
        integer, intent(in) :: a
        x = 77            ! change x while f runs
        print *, a
    end subroutine
end module
```

| Call | `value` | `by_reference` | `a` is | Prints |
|------|---------|----------------|--------|--------|
| `call f(x)` | `Var x` | `true` | `x` itself | 77 |
| `call f((x))` | `Var x` | `false` | a copy of `x` | 1 |
| `call f(x + 1)` | `IntegerBinOp` | `false` | the result, in a temporary | 2 |

`(x)` is an expression in Fortran, not a variable (F2023 R1001). ASR does not
keep the parentheses, so `call f(x)` and `call f((x))` have the same `value`:
only `by_reference` tells them apart. (`call f(x)` is not valid here, because
`f` changes `x` while `a` is associated with it. It shows what sharing means.)

The flag is the final answer for each argument. A pass or a backend does not
have to look at the dummy argument or at the kind of expression to know whether
a copy is needed.

### Passed by reference

`by_reference` is `true` exactly when `value` designates a variable and none of
the cases in the next section applies. The variable can be:

| Actual argument | Example |
|-----------------|---------|
| a variable | `call f(x)`, `call f(arr)` |
| an array element | `call f(arr(2))` |
| an array section | `call f(arr(2:3))`, `call f(arr(1:5:2))` |
| a component | `call f(s%n)`, `call f(s%list(2)%n)` |
| a substring | `call f(str(1:3))` |
| the real or imaginary part of a complex variable | `call f(z%re)` |
| an allocatable variable, a pointer or its target | `call f(p)` |
| a pointer that a function reference returns: its target is a variable | `call f(get_pointer())`, but not `call f((get_pointer()))` |
| the variable that a conditional argument chooses | `x` or `y` in `call f((c ? x : y))`, but not `(x)` in `call f((c ? (x) : y))`, and neither of them in `call f(((c ? x : y)))` |
| the object of a type-bound call | `s` in `call s%method()` |
| an operand of a defined operator | `x` and `y` in `x .op. y` |
| the left side of a defined assignment | `a` in `a = b` |
| a procedure pointer, if the dummy argument is a procedure pointer | `call f(proc_ptr)` |

A view of the variable, such as an
[ArrayPhysicalCast](../expression_nodes/ArrayPhysicalCast.md) around it or a
[Cast](../expression_nodes/Cast.md) from a class to a type, still designates the
variable. The intent of the dummy argument does not matter: `intent(in)` only
promises that the procedure does not change it.

### Passed by value

`by_reference` is `false` in all the other cases.

**`value` is a variable, but the procedure gets a copy of it:**

| Case | Example | Why |
|------|---------|-----|
| a variable in parentheses | `call f((x))`, `call f((arr(2:3)))` | `(x)` is an expression |
| an operand in parentheses of a defined operator | `(x) .op. y` | the same: it is the call `op((x), y)` |
| the right side of a defined assignment | `b` in `a = b` | it is defined as `call assign(a, (b))` (F2023 15.4.3.4.3) |
| the dummy argument has the VALUE attribute | `call f(x)` with `integer, value :: a` | that is what VALUE means. An array passed to a scalar VALUE dummy argument of an elemental procedure is the only exception, see below |
| an array section with a vector subscript, unless the procedure is elemental | `call f(arr([1, 3]))` | the elements are gathered into a temporary, and the procedure must not change them. An elemental procedure gets each element by reference |

**`value` is not a variable:**

| Case | Example |
|------|---------|
| a constant | `call f(5)`, or `call f(n)` with `integer, parameter :: n = 5` |
| the result of an operation or a conversion | `call f(x + 1)`, `call f(real(x))` |
| a defined operation, also if its function returns a pointer: only a function reference is a variable (F2023 R902). It is by reference if the dummy argument is a pointer, `intent(out)` or `intent(inout)` | `call f(x .op. y)` |
| a unary plus: ASR has no node for it, so `value` is the variable, as for `(x)` | `call f(+x)` |
| the result of a function that is not a pointer | `call f(g(x))` |
| a constructor | `call f([1, 2, 3])`, `call f(t(1))` |
| `null()` | `call f(null())` |
| a procedure | `call f(sin)` |
| an absent optional argument: `value` is `nil` | `call f()` |

**The argument is not one of a call:** the arguments of a
[StructConstructor](../expression_nodes/StructConstructor.md) and a
[StructConstant](../expression_nodes/StructConstant.md) are the values of the
components.

A [GpuKernelLaunch](../statement_nodes/GpuKernelLaunch.md) is not a call either:
it passes arrays and variables of derived type by reference, because the host
sees what the kernel changes, and scalars by value.

### When the compiler makes a copy

| Argument | Copy | Copied back |
|----------|------|-------------|
| by reference, usable as it is | none | |
| by reference, but the procedure needs another layout | before the call | after the call, if the procedure may change it |
| by value, `value` is a variable | before the procedure runs | never |
| by value, `value` is any other expression | none: its result is stored in a temporary | never |

**By reference, with a copy.** The dummy argument `a(n)` of

```fortran
subroutine scale(a, n)
    integer, intent(in) :: n
    integer, intent(inout) :: a(n)
    a = 10 * a
end subroutine
```

is contiguous in memory, but `arr(1:5:2)` is not. With `arr = [1, 2, 3, 4, 5, 6]`,

```fortran
call scale(arr(1:5:2), 3)
```

is executed as

```fortran
tmp = arr(1:5:2)
call scale(tmp, 3)
arr(1:5:2) = tmp
```

and `arr` becomes `[10, 2, 30, 4, 50, 6]`. The argument is still `by_reference`:
the procedure changes the caller's variable, and the temporary is only how the
compiler implements that.

**By value.** The copy keeps the old value. With `arr = [1, 2, 3]`,

```fortran
call look((arr), arr)

subroutine look(a, b)
    integer, intent(in) :: a(:)
    integer, intent(inout) :: b(:)
    b = 0
    print *, a            ! 1 2 3
end subroutine
```

is executed as

```fortran
tmp = arr
call look(tmp, arr)
```

**Who makes the copy.** The `array_struct_temporary` pass copies arrays,
characters and derived types into a temporary before the statement. The
argument is then the temporary, and `by_reference` is `true`: the dummy argument
is that temporary.

If an argument is in an arm of a conditional expression, the copy is made only
if that arm is chosen: `(allocated(a) ? f((a)) : 0)` does not read `a` if it is
not allocated. The same holds for the right operand in
`allocated(a) .and. f((a))`: the LLVM backend does not evaluate it if the left one
is false.

An elemental procedure with an array argument is called once per element, but a
scalar argument that is passed by value has the same value in each of these
calls. With `x = [1, 2, 3]`, `call add((x(2)), x)` adds 2 to each element, also
to those after `x(2)`, which is 4 by then. So the pass stores the scalar, of any
type, in a temporary before the first call. It does the same with a scalar that
the assignment of the results changes, even if the function is pure:
`x = f(x(1), x)`. (A scalar that may be absent, because it is an optional dummy
argument itself, an allocatable variable or a pointer, is not stored.)

For an array passed to a scalar dummy argument of an elemental procedure,
`by_reference` tells where the elements come from: from the variable, when the
procedure is called for each of them, or from a copy of the array made before the
first call. This is also so if the dummy argument has the VALUE attribute, which
only means that each call gets a copy of its element. With

```fortran
elemental subroutine put(b, a)
    integer, intent(out) :: b
    integer, value :: a
    b = a
end subroutine
```

and `x = [1, 2, 3, 4]`:

| Call | `by_reference` of the second argument | `x` afterwards |
|------|----------------|----------------|
| `call put(x(2:4), x(1:3))` | `true`: each call reads the element that the previous one defined | `[1, 1, 1, 1]` |
| `call put(x(2:4), (x(1:3)))` | `false`: all elements are read first | `[1, 1, 2, 3]` |

(The compiler still copies a component of the elements of an array, such as
`y(1:3)%n`, before the first call in both cases.)

The `array_op` pass replaces the call by a loop over the elements. The argument is a
scalar then, so `by_reference` is `false` for a VALUE dummy argument, as in any
other call.

Where nothing can tell the difference, the pass makes no copy and passes the
variable itself, again with `by_reference` set to `true`. That is the case for:

- a reference to a pure procedure that cannot define the variable through another
  argument: `f((a), b)` needs no copy of `a` if `f` is a pure function, but
  `call s((a), a)` does if `s` is a pure subroutine that defines its second
  argument. If the variable is a target, a pure procedure can also define it
  through the address in a VALUE dummy argument, e.g. a pointer component;
- a defined assignment `a = b` whose two sides cannot share storage, if the
  procedure cannot change `b` in any other way either: because it is pure, or
  because `b` is a local variable or a dummy argument that it has no access to. A
  variable of a module, a target and a variable of a scoping unit with internal
  procedures are copied, because the procedure may define them. (A defined
  assignment in a WHERE construct is not copied yet; the LLVM backend cannot
  compile it either.)

The same holds for an argument that is not a variable: once a pass has stored
the value of `[1, 2, 3]` in a temporary, the argument is that temporary, passed
by reference. It needs no second copy.

The result of `transfer(x, c)` for a character `c` is not stored by the LLVM
backend, which reads the characters of `x` instead. So the pass stores it in a
temporary, too.

The LLVM backend copies the scalars of the other types at the call, because the
call may not be evaluated: in `i <= n .and. f((a(i)))`, a copy made before the
statement would read `a(i)` out of bounds. The other backends do not look at
`by_reference` yet, so they pass these scalars by reference. (The Fortran backend
prints the parentheses.)

**A dummy argument with the VALUE attribute.** The LLVM backend passes a number or
a logical value itself. A procedure copies its other VALUE dummy arguments when it
starts, except for two kinds that the `array_struct_temporary` pass copies before
the statement:

- a polymorphic dummy argument, e.g. `class(t), value :: a`;
- an array dummy argument that is not an explicit-shape array, e.g.
  `integer, value :: a(:)`, or whose elements refer to other storage: a derived type
  with character, allocatable or pointer array components. The same holds for every
  array dummy argument of a `bind(c)` interface body, because the procedure can be a C
  function.

The calls of an elemental procedure for the elements of an array get the same copy
of a scalar, or the elements themselves. So the pass also adds a copy of a
polymorphic scalar dummy argument to an elemental procedure that may change it.

The entry points of a procedure with ENTRY statements copy their own dummy
arguments, and pass the copies by reference to the procedure that has the body.

If the dummy argument is optional and the actual argument may be absent, the pass
copies it only if it is present. A constant is copied too, because the procedure
may change its dummy argument. Passing an assumed-size array to such an array
dummy argument is an error, because the caller does not know how many elements to
copy. The procedure copies the other explicit-shape arrays, because it knows their
size.

**On a GPU.** The same pass makes the copies in a kernel. They are local variables
of the kernel. A kernel cannot copy an object with allocatable components, or an
array whose size the host does not know. So a polymorphic or array VALUE dummy
argument of a pure procedure gets the variable itself if nothing defines the dummy
argument or the variable during the call.

### What the verifier checks

- An argument that is `by_reference` designates a variable, and the dummy
  argument does not have the VALUE attribute, unless an array is passed to a scalar
  dummy argument of an elemental procedure.
- An argument that designates a variable is `by_reference` if the dummy argument
  is allocatable, a pointer, `intent(out)` or `intent(inout)`: these need the
  variable. So `call f((x))` is an error for an `intent(out)` dummy argument.
- An absent argument (`nil`) and an argument of a constructor are never
  `by_reference`.
- An argument of a `GpuKernelLaunch` is `by_reference` exactly if it is an array or
  a variable of derived type.

## Examples

`call f(x)`:

```text
(call_arg
  :value (Var
    :v (SymbolRef 2 "x")
  )
  :by_reference true
)
```

`call f((x))`:

```text
(call_arg
  :value (Var
    :v (SymbolRef 2 "x")
  )
  :by_reference false
)
```

`call f(5)`:

```clojure
(call_arg
  :value (IntegerConstant
    :n 5
    :type (Integer
      :kind 4
    )
    :intboz_type :Decimal
  )
  :by_reference false
)
```

The last one comes from this complete ASR text document:

```{literalinclude} ../../examples/functioncall.asr
:language: clojure
```

## See Also

[FunctionCall](../expression_nodes/FunctionCall.md), [SubroutineCall](../statement_nodes/SubroutineCall.md), [presence](../enum_nodes/presence.md), [StructConstructor](../expression_nodes/StructConstructor.md)
