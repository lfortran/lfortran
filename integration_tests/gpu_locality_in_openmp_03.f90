! A procedure called by one thread of a parallel region offloads a
! do concurrent whose kernel result the host reads right after the launch:
! the index of an inner DO loop that is a module variable, a scalar that one
! iteration defines, and a reduction. The host waits for the kernel inside
! the procedure, so the other threads of the team wait for nothing.
module gpu_locality_in_openmp_03_m
implicit none
integer :: k
contains

subroutine add_index(a)
integer, intent(inout) :: a(:)
integer :: i
do concurrent (i = 1:size(a))
    do k = 1, 3
        a(i) = a(i) + k + i
    end do
end do
end subroutine

subroutine find(a, wanted, pos)
integer, intent(in) :: a(:), wanted
integer, intent(out) :: pos
integer :: i
pos = 0
do concurrent (i = 1:size(a))
    if (a(i) == wanted) pos = i
end do
end subroutine

subroutine total(a, s)
integer, intent(in) :: a(:)
integer, intent(out) :: s
integer :: i
s = 0
do concurrent (i = 1:size(a)) reduce(+: s)
    s = s + a(i)
end do
end subroutine

end module

program gpu_locality_in_openmp_03
use gpu_locality_in_openmp_03_m
implicit none
integer, parameter :: n = 4096
integer :: a(n), pos, s

a = 0
k = -3
pos = -1
s = -1
!$omp parallel
!$omp single
call add_index(a)
!$omp end single
!$omp end parallel
if (sum(a) /= 6*n + 3*(n*(n + 1)/2)) error stop 1

!$omp parallel
!$omp single
call find(a, 6 + 3*77, pos)
!$omp end single
!$omp end parallel
if (pos /= 77) error stop 2

!$omp parallel
!$omp single
call total(a, s)
!$omp end single
!$omp end parallel
if (s /= 6*n + 3*(n*(n + 1)/2)) error stop 3

print *, "ok"
end program
