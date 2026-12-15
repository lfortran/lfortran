! Function results whose len is a specification expression of the dummies:
! x%n, max(a%n, b%n), a%n + b%n, and an integer dummy. Each reference creates
! a result with that call's len (15.3.3, 15.5.3): calling the same function
! with different lens in sequence, in both orders and twice in one
! expression, must never reuse an earlier call's len. Results are passed
! directly to an assumed-len dummy.
module pdt_len_28_m
    implicit none

    type :: seq(n)
        integer, len :: n
        integer :: x(n)
    end type

contains

    function iota(m) result(r)
        integer, intent(in) :: m
        type(seq(m)) :: r
        integer :: i
        r%x = [(i, i = 1, m)]
    end function

    function rev(a) result(r)
        type(seq(*)), intent(in) :: a
        type(seq(a%n)) :: r
        r%x = a%x(a%n:1:-1)
    end function

    function padded_sum(a, b) result(r)
        type(seq(*)), intent(in) :: a, b
        type(seq(max(a%n, b%n))) :: r
        r%x = 0
        r%x(1:a%n) = a%x
        r%x(1:b%n) = r%x(1:b%n) + b%x
    end function

    function concat(a, b) result(r)
        type(seq(*)), intent(in) :: a, b
        type(seq(a%n + b%n)) :: r
        r%x(1:a%n) = a%x
        r%x(a%n + 1:) = b%x
    end function

    integer function len_of(a)
        type(seq(*)), intent(in) :: a
        len_of = a%n
        if (size(a%x) /= a%n) error stop "len_of: size"
    end function

    integer function total(a)
        type(seq(*)), intent(in) :: a
        total = sum(a%x)
    end function

end module

program pdt_len_28
    use pdt_len_28_m
    implicit none
    type(seq(4)) :: a
    type(seq(2)) :: b

    a%x = [1, 2, 3, 4]
    b%x = [10, 20]

    if (len_of(rev(a)) /= 4) error stop "rev(a) len 1"
    if (len_of(rev(b)) /= 2) error stop "rev(b) len 1"
    if (len_of(rev(a)) /= 4) error stop "rev(a) len 2"
    if (total(rev(b)) /= 30) error stop "total(rev(b))"
    if (len_of(rev(b)) + len_of(rev(a)) /= 6) error stop "rev both in one expression"

    if (len_of(iota(5)) /= 5) error stop "iota(5)"
    if (len_of(iota(1)) /= 1) error stop "iota(1)"
    if (total(iota(3)) /= 6) error stop "total(iota(3))"
    if (total(iota(7)) /= 28) error stop "total(iota(7))"

    if (len_of(padded_sum(a, b)) /= 4) error stop "padded_sum(a, b) len"
    if (len_of(padded_sum(b, a)) /= 4) error stop "padded_sum(b, a) len"
    if (total(padded_sum(b, b)) /= 60) error stop "padded_sum(b, b)"
    associate (s => padded_sum(b, a))
        if (any(s%x /= [11, 22, 3, 4])) error stop "padded_sum values"
    end associate

    if (len_of(concat(a, b)) /= 6) error stop "concat(a, b) len"
    if (len_of(concat(b, concat(b, a))) /= 8) error stop "nested concat len"
    associate (c => concat(b, rev(a)))
        if (c%n /= 6) error stop "concat(b, rev(a))%n"
        if (any(c%x /= [10, 20, 4, 3, 2, 1])) error stop "concat(b, rev(a)) values"
    end associate
    associate (c => rev(concat(iota(2), iota(3))))
        if (c%n /= 5) error stop "rev(concat)%n"
        if (any(c%x /= [3, 2, 1, 2, 1])) error stop "rev(concat) values"
    end associate
    print *, "ok"
end program
