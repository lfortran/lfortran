module openmp_148_m
implicit none
contains

integer function add_100(a)
    integer, intent(inout) :: a
    a = a + 100
    add_100 = 1
end function

end module

program openmp_148
! A scalar that one iteration of a parallel loop defines through a function
! that defines its argument, and that the program reads after the loop:
! what the function defines is stored back after the statement that
! references it.
use openmp_148_m, only: add_100
implicit none
integer, parameter :: n = 64
integer :: i, k, y, b(n)

k = -1
!$omp parallel do private(y)
do i = 1, n
    if (i == 7) then
        k = 7
        y = add_100(k)
    end if
    b(i) = i
end do
!$omp end parallel do
print *, k
if (k /= 107) error stop 1
if (sum(b) /= n*(n + 1)/2) error stop 2
print *, "ok"
end program
