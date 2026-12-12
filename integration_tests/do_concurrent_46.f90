program do_concurrent_46
! A parallel loop inside a SELECT CASE construct: the statements that run
! after it are read as for a loop inside an IF, so a work array of the
! iteration and a scalar temporary get a copy in each thread, and a scalar
! one iteration defines keeps the value of that iteration.
implicit none
integer, parameter :: n = 200000
real(8) :: t(2), b(n), s
integer :: i, mode, nbad, found

mode = 2
found = -1
select case (mode)
case (1)
    b = 0
case (2)
    do concurrent (i = 1:n)
        t(1) = real(i, 8)
        t(2) = 2*real(i, 8)
        s = t(1) + t(2)
        b(i) = s + t(2)
        if (i == 17) found = i
    end do
case default
    b = -1
end select
nbad = 0
do i = 1, n
    if (abs(b(i) - 5*real(i, 8)) > 1d-9) nbad = nbad + 1
end do
print *, "wrong elements:", nbad, found
if (nbad /= 0) error stop 1
if (found /= 17) error stop 2
print *, "ok"
end program
