module openmp_lastprivate_01_mod
implicit none
contains

    ! An orphaned worksharing loop: the dummy argument refers to a variable
    ! that the enclosing parallel region shares.
    subroutine orphaned_last(n, last)
    integer, intent(in) :: n
    integer, intent(inout) :: last
    integer :: i
    !$omp do lastprivate(last)
    do i = 1, n
        last = 3*i
    end do
    !$omp end do
    end subroutine

end module

program openmp_lastprivate_01
use openmp_lastprivate_01_mod, only: orphaned_last
implicit none
integer, parameter :: n = 37
integer :: i, j, k, last, last2, first_last
real :: r
logical :: flag
complex :: z
integer :: a(n)
integer, parameter :: nbig = 100000
integer :: b(nbig)

! The issue's reproducer: a combined parallel do and a do inside a
! parallel region.
last = -1
last2 = -1
!$omp parallel do schedule(dynamic) private(i) lastprivate(last) num_threads(4)
do i = 1, 10
    last = 10*i
end do
!$omp end parallel do
!$omp parallel num_threads(4)
!$omp do lastprivate(last2)
do i = 1, 10
    last2 = 20*i
end do
!$omp end do
!$omp end parallel
print '(2i5)', last, last2
if (last /= 100 .or. last2 /= 200) error stop 1

! Every schedule of a combined parallel do.
last = -1
!$omp parallel do lastprivate(last) num_threads(4)
do i = 1, n
    last = i
end do
!$omp end parallel do
if (last /= n) error stop 2

last = -1
!$omp parallel do schedule(static, 2) lastprivate(last) num_threads(4)
do i = 1, n
    last = i
end do
!$omp end parallel do
if (last /= n) error stop 3

last = -1
!$omp parallel do schedule(static) lastprivate(last) num_threads(4)
do i = 1, n
    last = i
end do
!$omp end parallel do
if (last /= n) error stop 4

last = -1
!$omp parallel do schedule(guided) lastprivate(last) num_threads(4)
do i = 1, n
    last = i
end do
!$omp end parallel do
if (last /= n) error stop 5

last = -1
!$omp parallel do schedule(dynamic, 3) lastprivate(last) num_threads(4)
do i = 1, n
    last = i
end do
!$omp end parallel do
if (last /= n) error stop 6

! The value comes from the sequentially last iteration, not from the
! iteration that finished last.
last = -1
!$omp parallel do schedule(dynamic) lastprivate(last) num_threads(4)
do i = n, 1, -1
    last = i
end do
!$omp end parallel do
if (last /= 1) error stop 7

! The iteration variable is left one step past its last value, as a
! sequential loop leaves it.
i = -1
!$omp parallel do lastprivate(i) num_threads(4)
do i = 1, n
    a(i) = i
end do
!$omp end parallel do
if (i /= n + 1) error stop 8
if (any(a /= [(k, k = 1, n)])) error stop 9

i = -1
k = 3
!$omp parallel num_threads(4)
!$omp do lastprivate(i) schedule(dynamic)
do i = 2, n, k
    a(i) = -i
end do
!$omp end do
!$omp end parallel
if (i /= 38) error stop 10

! Collapsed loops, with the variables of both loops listed.
last = -1
i = -1
j = -1
!$omp parallel do collapse(2) lastprivate(last, i, j) num_threads(4)
do i = 1, 5
    do j = 1, 7
        last = 10*i + j
    end do
end do
!$omp end parallel do
if (last /= 57 .or. i /= 6 .or. j /= 8) error stop 11

! The variable of a sequential loop inside the partitioned loop.
j = -1
!$omp parallel do lastprivate(j) num_threads(4)
do i = 1, n
    do j = 1, i
        a(i) = j
    end do
end do
!$omp end parallel do
if (j /= n + 1) error stop 12

! A variable that is firstprivate too starts from the original value in
! every thread, and only the last iteration changes it.
first_last = 5
!$omp parallel do firstprivate(first_last) lastprivate(first_last) num_threads(4)
do i = 1, n
    if (i == n) first_last = 2*first_last
end do
!$omp end parallel do
if (first_last /= 10) error stop 13

first_last = 5
!$omp parallel num_threads(4)
!$omp do firstprivate(first_last) lastprivate(first_last) schedule(static, 1)
do i = 1, n
    if (i == n) first_last = 3*first_last
end do
!$omp end do
!$omp end parallel
if (first_last /= 15) error stop 15

! Other types.
r = -1.0
flag = .false.
z = (0.0, 0.0)
!$omp parallel do lastprivate(r, flag, z) num_threads(4)
do i = 1, n
    r = 0.5*i
    flag = (i == n)
    z = cmplx(i, -i)
end do
!$omp end parallel do
if (abs(r - 0.5*n) > 1e-6) error stop 16
if (.not. flag) error stop 17
if (abs(z - cmplx(n, -n)) > 1e-6) error stop 18

! An orphaned worksharing loop, and nowait.
last = -1
!$omp parallel num_threads(4)
call orphaned_last(n, last)
!$omp end parallel
if (last /= 3*n) error stop 19

last = -1
!$omp parallel num_threads(4)
!$omp do lastprivate(last)
do i = 1, n
    last = i
end do
!$omp end do nowait
!$omp barrier
!$omp end parallel
if (last /= n) error stop 20

! A worksharing loop inside a BLOCK of the parallel region.
i = -1
!$omp parallel num_threads(4)
block
    !$omp do lastprivate(i)
    do i = 1, n
        a(i) = 2*i
    end do
    !$omp end do
end block
!$omp end parallel
if (i /= n + 1) error stop 21
if (any(a /= [(2*k, k = 1, n)])) error stop 22

! A later worksharing loop of the region over the same iteration variable
! still gives every thread a variable of its own, so it leaves the original
! as the lastprivate clause did (or, without OpenMP, as the sequential loop
! does).
i = -1
!$omp parallel num_threads(4)
!$omp do lastprivate(i)
do i = 1, 8
end do
!$omp end do
!$omp do
do i = 1, nbig
    b(i) = i
end do
!$omp end do
!$omp end parallel
if (i /= 9 .and. i /= nbig + 1) error stop 23
if (any(b /= [(k, k = 1, nbig)])) error stop 24

print *, "ok"
end program
