! The end directive of a loop construct is optional: the construct ends with
! its DO loop, and the statements after it are not part of it
module openmp_optional_end_1_mod
implicit none
contains

subroutine fill(a, total)
    integer, intent(out) :: a(:)
    integer, intent(out) :: total
    integer :: i
!$omp parallel do
    do i = 1, size(a)
        a(i) = i
    end do
    total = sum(a)
end subroutine

subroutine fill_collapsed(b)
    integer, intent(out) :: b(:, :)
    integer :: i, j
!$omp parallel do collapse(2)
    do j = 1, size(b, 2)
        do i = 1, size(b, 1)
            b(i, j) = i + 10*j
        end do
    end do
    b(1, 1) = -1
end subroutine

subroutine set_five(k)
    integer, intent(out) :: k
    k = 5
end subroutine

subroutine call_set_five(k)
    integer, intent(out) :: k
    call set_five(k)
end subroutine

end module

program openmp_optional_end_1
use openmp_optional_end_1_mod
implicit none
integer :: a(10), b(3, 4), c(8), d(6), k, total, i, n

call fill(a, total)
if (sum(a) /= 55) error stop
if (total /= 55) error stop
call fill_collapsed(b)
if (b(1, 1) /= -1) error stop
if (b(3, 4) /= 43) error stop
call call_set_five(k)
if (k /= 5) error stop

!$omp parallel shared(c)
!$omp do
do i = 1, size(c)
    c(i) = 2*i
end do
!$omp end parallel
if (sum(c) /= 72) error stop

n = 0
if (n == 0) then
!$omp parallel do
    do i = 1, size(d)
        d(i) = i
    end do
    n = 1
end if
if (n /= 1) error stop
if (sum(d) /= 21) error stop

!$omp parallel do
do i = 1, size(a)
    a(i) = 3*i
end do
!$omp end parallel do
if (sum(a) /= 165) error stop

n = 0
!$omp parallel do shared(n)
do i = 1, 100
!$omp atomic
    n = n + 1
end do
if (n /= 100) error stop

!$omp parallel do
do i = 1, size(a)
    a(i) = 0
end do
if (any(a /= 0)) error stop
print *, "ok"
end program
