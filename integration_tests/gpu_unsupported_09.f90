! Input/output statements in a do concurrent body that never run: under an IF
! whose condition is a named constant that is false, in the branch of an IF
! that a named constant does not select, and in a CASE that a named constant does
! not select. Code that never runs is not on the unsupported list, so the
! loop is offloaded without --fast as well, unless --gpu-allow-cpu-fallback
! is given.
program gpu_unsupported_09
implicit none
logical, parameter :: debug = .false.
integer, parameter :: mode = 2
integer, parameter :: n = 100
integer :: a(n), b(n), c(n), i
do concurrent (i = 1:n)
    if (debug) print *, "x"
    a(i) = 2*i
    if (.not. debug) then
        b(i) = 3*i
    else
        print *, "b", i
        b(i) = 0
    end if
    select case (mode)
    case (1)
        print *, "c", i
        c(i) = 0
    case (2)
        c(i) = 4*i
    case default
        c(i) = 0
    end select
end do
do i = 1, n
    if (a(i) /= 2*i) error stop 1
    if (b(i) /= 3*i) error stop 2
    if (c(i) /= 4*i) error stop 3
end do
print *, sum(a), sum(b), sum(c)
end program
