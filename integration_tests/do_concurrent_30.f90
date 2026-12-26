program do_concurrent_30
! A scalar each iteration defines, then passes to a procedure that
! defines it again, is a temporary of the iteration (#15241).
implicit none
integer, parameter :: n = 1000000
integer :: i, x
logical :: ok(n)

do concurrent (i = 1:n)
    x = i
    call work(x)
    ok(i) = x == 2*i
end do
print *, count(ok)
if (count(ok) /= n) error stop

contains

pure subroutine work(y)
    integer, intent(inout) :: y
    y = 2*y
end subroutine

end program
