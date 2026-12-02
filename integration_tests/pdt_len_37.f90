! Defined operations and defined assignment on len PDTs (10.1.6, 10.2.1.4,
! 15.4.3.4.2-3): operator(+) for t(*)+t(*) and t(*)+real returning
! type(t(a%n)), used in nested expressions, and a user assignment(=) with
! assumed-len dummies that also accepts operands of different lens (the user
! routine is called instead of intrinsic assignment, counted by a counter).
module pdt_len_37_m
    implicit none

    type :: vec(n)
        integer, len :: n
        real :: x(n)
    end type

    integer :: assign_calls = 0

    interface operator(+)
        module procedure :: add_vv, add_vr
    end interface

    interface assignment(=)
        module procedure :: assign_vv
    end interface

contains

    integer function rt(i)
        integer, intent(in) :: i
        rt = i + command_argument_count()
    end function

    function add_vv(a, b) result(r)
        type(vec(*)), intent(in) :: a, b
        type(vec(a%n)) :: r
        if (a%n /= b%n) error stop "add_vv: len mismatch"
        r%x = a%x + b%x
    end function

    function add_vr(a, s) result(r)
        type(vec(*)), intent(in) :: a
        real, intent(in) :: s
        type(vec(a%n)) :: r
        r%x = a%x + s
    end function

    subroutine assign_vv(lhs, rhs)
        type(vec(*)), intent(inout) :: lhs
        type(vec(*)), intent(in) :: rhs
        integer :: k
        assign_calls = assign_calls + 1
        k = min(lhs%n, rhs%n)
        lhs%x = 0
        lhs%x(1:k) = rhs%x(1:k)
    end subroutine

    subroutine run(n)
        integer, intent(in) :: n
        type(vec(n)) :: a, b, c
        integer :: before
        a%x = 1
        b%x = 2
        before = assign_calls
        c = a + b + 0.5
        if (assign_calls /= before + 1) error stop "run: defined assignment not used"
        if (any(abs(c%x - 3.5) > 1e-6)) error stop "run: a + b + 0.5"
        c = (a + 1.0) + (b + c)
        if (any(abs(c%x - 7.5) > 1e-6)) error stop "run: nested"
    end subroutine

end module

program pdt_len_37
    use pdt_len_37_m
    implicit none
    type(vec(3)) :: a, b
    type(vec(5)) :: big

    a%x = [1, 2, 3]
    b%x = [10, 20, 30]
    b = a + b
    if (assign_calls /= 1) error stop "assign_calls 1"
    if (any(abs(b%x - [11, 22, 33]) > 1e-6)) error stop "b = a + b"
    big = a
    if (assign_calls /= 2) error stop "assign_calls 2"
    if (any(abs(big%x - [1, 2, 3, 0, 0]) > 1e-6)) error stop "big = a"
    a = big + 100.0
    if (any(abs(a%x - [101, 102, 103]) > 1e-6)) error stop "a = big + 100"
    associate (s => a + a + a)
        if (s%n /= 3 .or. abs(sum(s%x) - 918) > 1e-3) error stop "a + a + a"
    end associate
    call run(rt(2))
    call run(rt(6))
    print *, "ok"
end program
