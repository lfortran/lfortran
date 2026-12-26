module do_concurrent_34_m
implicit none
contains

subroutine smooth(n, m, a, b)
    integer, intent(in) :: n, m
    real(8), intent(in) :: a(n)
    real(8), intent(out) :: b(n)
    real(8) :: w(m), s
    integer :: i, k
    do concurrent (i = 1:n)
        do k = 1, m
            w(k) = a(i) + k
        end do
        s = 0
        do k = 1, m
            s = s + w(k)
        end do
        b(i) = s
    end do
end subroutine

end module

program do_concurrent_34
! A loop in a procedure with dummy-argument arrays, an automatic work array
! and a scalar temporary.
use do_concurrent_34_m, only: smooth
implicit none
integer, parameter :: n = 100000, m = 6
real(8) :: a(n), b(n)
integer :: i

do i = 1, n
    a(i) = real(i, 8)
end do
call smooth(n, m, a, b)
do i = 1, n
    if (abs(b(i) - (m*a(i) + m*(m + 1)/2)) > 1d-9) error stop
end do
print *, "ok"
end program
