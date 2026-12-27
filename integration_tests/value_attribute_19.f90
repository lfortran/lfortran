! VALUE dummy arguments of a procedure with ENTRY: each entry point copies its
! own dummy arguments, and none that it does not have. A character dummy
! argument has its declared length, not the length of the actual argument.
module value_attribute_19_mod
    implicit none
    type :: t
        integer :: n = 0
    end type
    type :: owner
        integer, allocatable :: v(:)
    end type
contains
    subroutine integers(a, n, total)
        integer, intent(in) :: n
        integer, value :: a(n)
        real(8), value :: b(n)
        integer, intent(out) :: total
        total = sum(a)
        a = 0
        return
    entry reals(b, n, total)
        total = nint(sum(b))
        b = 0
    end subroutine
    subroutine characters(c, n)
        integer, intent(in) :: n
        character(*), value :: c(n)
        type(t), value :: x(n)
        type(owner), value :: o(n)
        if (any(c /= ["ab", "cd"])) error stop 1
        c = "x"
        return
    entry structures(x, n)
        if (any(x%n /= [1, 2, 3])) error stop 2
        x%n = 0
        return
    entry owners(o, n)
        if (o(1)%v(1) /= 5 .or. o(2)%v(1) /= 6) error stop 3
        o(1)%v = 0
    end subroutine
    subroutine scalars(i, x, c, total)
        integer, value :: i, j
        type(t), value :: x, y
        character(*), value :: c
        character(3), value :: d
        integer, intent(out) :: total
        total = i + x%n + len(c)
        i = 0
        x%n = 0
        c = "x"
        return
    entry other_scalars(j, d, y, total)
        total = j + y%n
        if (d /= "def") error stop 4
        j = 0
        y%n = 0
        d = "x"
    end subroutine
    pure integer function f(a, n) result(r)
        integer, value :: n
        integer, value :: a(n)
        real, value :: b(n)
        integer :: s
        a = a + 1
        r = sum(a)
        return
    entry g(b, n) result(s)
        b = 2 * b
        s = nint(sum(b))
    end function
    subroutine declared_length(a, n, l)
        integer, value :: n, l
        character(l), value :: a(n)
        if (len(a) /= 2 .or. size(a) /= 4) error stop 5
        if (any(a /= ["ab", "cd", "ef", "gh"])) error stop 6
        a = "x"
    end subroutine
end module

program value_attribute_19
    use value_attribute_19_mod
    implicit none
    integer :: i(3) = [1, 2, 3], j, total
    real(8) :: r(4) = [1, 2, 3, 4]
    character(2) :: c(2) = ["ab", "cd"]
    character(3) :: d = "def"
    character(4) :: long(2) = ["abcd", "efgh"]
    type(t) :: x(3), y
    type(owner) :: o(2)

    call integers(i, 3, total)
    if (total /= 6) error stop 7
    call reals(r, 4, total)
    if (total /= 10) error stop 8
    if (any(i /= [1, 2, 3]) .or. nint(sum(r)) /= 10) error stop 9

    x%n = [1, 2, 3]
    allocate(o(1)%v(1), o(2)%v(1))
    o(1)%v = 5
    o(2)%v = 6
    call characters(c, 2)
    call structures(x, 3)
    call owners(o, 2)
    if (any(c /= ["ab", "cd"]) .or. any(x%n /= [1, 2, 3])) error stop 10
    if (o(1)%v(1) /= 5) error stop 11

    j = 1
    y%n = 10
    call scalars(j, y, c(1), total)
    if (total /= 13) error stop 12
    call other_scalars(j, d, y, total)
    if (total /= 11) error stop 13
    if (j /= 1 .or. y%n /= 10 .or. c(1) /= "ab" .or. d /= "def") error stop 14

    if (f(i, 3) /= 9 .or. g([1.5, 2.0], 2) /= 7) error stop 15
    if (any(i /= [1, 2, 3])) error stop 16

    call declared_length(long, 4, 2)
    if (any(long /= ["abcd", "efgh"])) error stop 17
end program
