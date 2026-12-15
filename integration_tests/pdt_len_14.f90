! Structure constructors of len PDTs: t(n)(...) with positional and
! keyword component values, keyword type parameters in any order, a
! default len with the parameter list omitted, character components
! padded/truncated as in intrinsic assignment, nested constructors,
! constructors of extended types (parent components first) and
! constructors with run-time len values (7.5.10, 7.5.4.7, 7.5.9).
module pdt_len_14_m
    implicit none
    type :: pt(n)
        integer, len :: n
        real :: a(n)
        integer :: i
    end type

    type :: named(k, n)
        integer, kind :: k
        integer, len :: n
        character(len=n) :: label
        integer(k) :: code
    end type

    type :: dflt(n)
        integer, len :: n = 2
        integer :: v(n)
    end type

    type :: wrap(n)
        integer, len :: n
        type(pt(n)) :: inner
        type(dflt) :: d
    end type

    type, extends(pt) :: ext(m)
        integer, len :: m
        integer :: extra(m)
    end type
contains
    subroutine runtime_case(n)
        integer, intent(in) :: n
        type(pt(n)) :: x
        integer :: i
        x = pt(n)([(real(i), i = 1, n)], -n)
        if (x%n /= n .or. size(x%a) /= n) error stop "runtime constructor params"
        if (sum(x%a) /= real(n*(n + 1)/2)) error stop "runtime constructor a"
        if (x%i /= -n) error stop "runtime constructor i"
    end subroutine
end module

program pdt_len_14
    use pdt_len_14_m
    implicit none
    type(pt(3)) :: p, q
    type(named(8, 4)) :: nm
    type(dflt) :: d
    type(wrap(2)) :: w
    type(ext(2, 3)) :: e

    p = pt(3)([1.0, 2.0, 3.0], 7)
    if (any(p%a /= [1.0, 2.0, 3.0]) .or. p%i /= 7) error stop "positional"
    q = pt(n=3)(i=8, a=[4.0, 5.0, 6.0])
    if (any(q%a /= [4.0, 5.0, 6.0]) .or. q%i /= 8) error stop "keywords"
    q = pt(3)(2.5, 9)
    if (any(q%a /= 2.5) .or. q%i /= 9) error stop "scalar broadcast to array component"

    nm = named(n=4, k=8)("abcdef", 12345678901_8)
    if (nm%label /= "abcd") error stop "label truncated"
    if (nm%code /= 12345678901_8) error stop "code"
    nm = named(8, 4)(code=1_8, label="xy")
    if (nm%label /= "xy  ") error stop "label padded"
    if (nm%code /= 1_8) error stop "code 2"

    d = dflt([5, 6])
    if (d%n /= 2 .or. any(d%v /= [5, 6])) error stop "default len constructor"
    d = dflt(2)([7, 8])
    if (any(d%v /= [7, 8])) error stop "explicit default len constructor"

    w = wrap(2)(pt(2)([1.0, 2.0], 3), dflt([4, 5]))
    if (w%inner%n /= 2 .or. any(w%inner%a /= [1.0, 2.0])) error stop "nested inner"
    if (w%inner%i /= 3 .or. any(w%d%v /= [4, 5])) error stop "nested d"
    w = wrap(2)(d=dflt(2)([0, 1]), inner=pt(2)(i=4, a=[9.0, 8.0]))
    if (any(w%inner%a /= [9.0, 8.0]) .or. w%inner%i /= 4) error stop "nested keywords"
    if (any(w%d%v /= [0, 1])) error stop "nested keywords d"

    e = ext(2, 3)([1.0, 2.0], 5, [6, 7, 8])
    if (any(e%a /= [1.0, 2.0]) .or. e%i /= 5) error stop "ext parent components"
    if (any(e%extra /= [6, 7, 8])) error stop "ext extra"
    e = ext(m=3, n=2)(extra=[1, 1, 1], i=0, a=[0.5, 0.5])
    if (sum(e%extra) /= 3 .or. e%i /= 0 .or. sum(e%a) /= 1.0) error stop "ext keywords"
    e = ext(2, 3)(pt=pt(2)([3.0, 4.0], 6), extra=[0, 0, 2])
    if (any(e%pt%a /= [3.0, 4.0]) .or. e%i /= 6 .or. sum(e%extra) /= 2) error stop "ext parent keyword"

    call runtime_case(4 + command_argument_count())
    call runtime_case(1)

    print *, "ok"
end program
