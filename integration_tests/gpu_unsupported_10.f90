! Input/output statements that never run, under an IF whose condition is a
! named constant that is false: in the procedures do concurrent loops call
! (a function, a subroutine, a function that subroutine calls, a subroutine
! only such code calls, a subroutine whose whole body is such code, and a
! BLOCK construct in a function), in a BLOCK and in an ASSOCIATE construct in
! a loop, and around a whole loop, in the program and in a subroutine. Code
! that never runs is not on the unsupported list wherever it is, so each
! loop is offloaded without --fast as well, unless --gpu-allow-cpu-fallback
! is given.
module gpu_unsupported_10_m
implicit none
logical, parameter :: debug = .false.
contains

    pure real function twice(x) result(r)
        real, intent(in) :: x
        character(len=20) :: s
        r = 2*x
        if (debug) then
            write(s, '(f10.3)') x
            if (s(1:1) == '*') r = 0
        end if
    end function

    pure subroutine add_one(x, y)
        real, intent(in) :: x
        real, intent(out) :: y
        character(len=20) :: s
        y = twice(x) + 1
        if (debug) then
            write(s, '(f10.3)') y
            call trace(s, y)
        end if
    end subroutine

    ! Called only from code that never runs.
    pure subroutine trace(s, y)
        character(len=*), intent(in) :: s
        real, intent(inout) :: y
        character(len=40) :: t
        write(t, '(a,f10.3)') s, y
        if (t(1:1) == '*') y = 0
    end subroutine

    pure real function thrice(x) result(r)
        real, intent(in) :: x
        character(len=20) :: s
        block
            real :: t
            t = 3*x
            if (debug) write(s, '(f10.3)') t
            r = t
        end block
    end function

    subroutine dump(x)
        real, intent(in) :: x(:)
        integer :: i
        if (debug) then
            do concurrent (i = 1:size(x))
                print *, i, x(i)
            end do
        end if
    end subroutine

    pure subroutine check(x, y)
        real, intent(in) :: x
        real, intent(inout) :: y
        character(len=20) :: s
        if (debug) then
            write(s, '(2f10.3)') x, y
            if (s(1:1) == '*') y = 0
        end if
    end subroutine

end module

program gpu_unsupported_10
use gpu_unsupported_10_m
implicit none
integer, parameter :: n = 2000
real :: a(n), b(n), c(n), d(n), e(n), f(n), g(n)
integer :: i
do i = 1, n
    a(i) = i
end do
do concurrent (i = 1:n)
    b(i) = twice(a(i))
end do
do concurrent (i = 1:n)
    call add_one(a(i), c(i))
    call check(a(i), c(i))
end do
do concurrent (i = 1:n)
    call add_one(b(i), d(i))
    d(i) = d(i) + twice(a(i))
end do
do concurrent (i = 1:n)
    block
        real :: t
        t = a(i) + 1
        if (debug) print *, i, t
        e(i) = 2*t
    end block
end do
do concurrent (i = 1:n)
    associate (t => a(i) - 1)
        if (debug) print *, i, t
        f(i) = 2*t
    end associate
end do
do concurrent (i = 1:n)
    g(i) = thrice(a(i))
end do
if (debug) then
    do concurrent (i = 1:n)
        print *, i, g(i)
    end do
end if
call dump(g)
if (any(b /= 2*a)) error stop 1
if (any(c /= 2*a + 1)) error stop 2
if (any(d /= 6*a + 1)) error stop 3
if (any(e /= 2*a + 2)) error stop 4
if (any(f /= 2*a - 2)) error stop 5
if (any(g /= 3*a)) error stop 6
print *, sum(b), sum(c), sum(d), sum(e), sum(f), sum(g)
end program
