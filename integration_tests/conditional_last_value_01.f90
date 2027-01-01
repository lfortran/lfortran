! A loop that conditionally assigns an expression keeps the last assigned
! value. With --fast it returned the sum (or the product) of several of them.
module conditional_last_value_01_mod
implicit none
integer, parameter :: dp = kind(0d0)
contains

subroutine last_difference(n, limit, x, nt, b)
integer, intent(in) :: n, nt
real(dp), intent(in) :: limit(2,*)
real(dp), intent(inout) :: x
real(dp), intent(out) :: b
integer :: i, k
do k = 1, nt
    b = 4.5_dp
    do i = 4, n
        if (x > limit(2,i)) b = 33 - 2._dp*i
    end do
    x = x*(1 - b/1000)
end do
end subroutine

subroutine last_product(n, limit, x, nt, b)
integer, intent(in) :: n, nt
real(dp), intent(in) :: limit(2,*)
real(dp), intent(inout) :: x
real(dp), intent(out) :: b
integer :: i, k
do k = 1, nt
    b = 1
    do i = 4, n
        if (x > limit(2,i)) b = 1.5_dp*i
    end do
    x = x*(1 - b/1000)
end do
end subroutine

! Conditional sums and products have to stay correct
subroutine sum_and_product(n, limit, x, nt, b)
integer, intent(in) :: n, nt
real(dp), intent(in) :: limit(2,*)
real(dp), intent(inout) :: x
real(dp), intent(out) :: b
integer :: i, k
b = 0
do k = 1, nt
    do i = 4, n
        if (x > limit(2,i)) b = b + limit(1,i)
    end do
end do
do i = 4, n
    if (b > limit(2,i)) x = x*limit(1,i)
end do
end subroutine

end module

program conditional_last_value_01
use conditional_last_value_01_mod
implicit none
real(dp) :: limit(2,20), x, b
integer :: n, last, zero

! The compiler must not know that the loops are short, it would not vectorize
! them after inlining
zero = command_argument_count()
limit(1,:) = 2
limit(2,:) = 1
do n = 4, 15
    last = n + zero
    x = 1e6_dp
    call last_difference(last, limit, x, 3, b)
    if (abs(b - (33 - 2*n)) > 1e-10_dp) error stop 1
    if (abs(x - 1e6_dp*(1 - (33 - 2*n)/1000._dp)**3) > 1e-6_dp) error stop 2

    x = 1e6_dp
    call last_product(last, limit, x, 3, b)
    if (abs(b - 1.5_dp*n) > 1e-10_dp) error stop 3
    if (abs(x - 1e6_dp*(1 - 1.5_dp*n/1000)**3) > 1e-6_dp) error stop 4

    x = 3
    call sum_and_product(last, limit, x, 3, b)
    if (abs(b - 6*(n - 3)) > 1e-10_dp) error stop 5
    if (abs(x - 3*2._dp**(n - 3)) > 1e-6_dp) error stop 6
end do
print *, "ok"
end program
