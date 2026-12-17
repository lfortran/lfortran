! A do concurrent the device runs inside an OpenMP construct the host
! threads run. The index of a loop in its body is the index of a sequential
! loop in the construct, which OpenMP makes private in the innermost
! parallel, task or teams construct around it unless a clause says
! otherwise: the variable outside the construct keeps its value. Without
! OpenMP the directives are comments and the Fortran rule leaves the index
! undefined after the loop, or defined by the one iteration that defines
! it, so those checks are compiled only with OpenMP. Each construct runs on
! one thread: the GPU runtime fails when the threads of a team use it at
! the same time (#20851).
program gpu_locality_in_openmp_02
implicit none
integer, parameter :: n = 64, m = 4
integer :: a(n), w(m, n), i, j, k
integer, parameter :: expected = 6*n + 3*(n*(n + 1)/2)

! In a single construct of a parallel construct.
a = 0
k = -3
!$omp parallel num_threads(1)
!$omp single
do concurrent (i = 1:n)
    do k = 1, 3
        a(i) = a(i) + k + i
    end do
end do
!$omp end single
!$omp end parallel
!$ if (k /= -3) error stop 1
if (sum(a) /= expected) error stop 2

! The index of a do concurrent and of a DO inside the do concurrent.
w = 0
j = -5
k = -3
!$omp parallel num_threads(1)
!$omp single
do concurrent (i = 1:n)
    do concurrent (j = 1:m)
        do k = 1, 3
            w(j, i) = w(j, i) + k + j
        end do
    end do
end do
!$omp end single
!$omp end parallel
!$ if (j /= -5) error stop 3
!$ if (k /= -3) error stop 4
if (sum(w) /= n*(6*m + 3*(m*(m + 1)/2))) error stop 5

! The loop inside a BLOCK.
a = 0
k = -3
!$omp parallel num_threads(1)
!$omp single
block
    integer :: t
    t = 0
    do concurrent (i = 1:n)
        do k = 1, 3
            a(i) = a(i) + k + i + t
        end do
    end do
end block
!$omp end single
!$omp end parallel
!$ if (k /= -3) error stop 6
if (sum(a) /= expected) error stop 7

! In a task construct, the innermost construct around the loop, of a
! parallel construct that makes the variable shared.
a = 0
k = -3
!$omp parallel shared(k) num_threads(1)
!$omp single
!$omp task
do concurrent (i = 1:n)
    do k = 1, 3
        a(i) = a(i) + k + i
    end do
end do
!$omp end task
!$omp end single
!$omp end parallel
!$ if (k /= -3) error stop 8
if (sum(a) /= expected) error stop 9

! In a section of a parallel sections construct.
a = 0
k = -3
!$omp parallel sections num_threads(1)
!$omp section
do concurrent (i = 1:n)
    do k = 1, 3
        a(i) = a(i) + k + i
    end do
end do
!$omp end parallel sections
!$ if (k /= -3) error stop 10
if (sum(a) /= expected) error stop 11

! An index the parallel construct names in a private clause.
a = 0
k = -3
!$omp parallel private(k) num_threads(1)
!$omp single
do concurrent (i = 1:n)
    do k = 1, 3
        a(i) = a(i) + k + i
    end do
end do
!$omp end single
!$omp end parallel
!$ if (k /= -3) error stop 12
if (sum(a) /= expected) error stop 13

! An index the do concurrent names shared, which one iteration defines.
a = 0
k = -3
!$omp parallel num_threads(1)
!$omp single
do concurrent (i = 1:n) shared(k, a)
    if (i == 7) then
        do k = 1, 3
            a(i) = a(i) + k
        end do
    else
        a(i) = i
    end if
end do
!$omp end single
!$omp end parallel
!$ if (k /= -3) error stop 14
if (a(7) /= 6 .or. a(1) /= 1 .or. a(n) /= n) error stop 15

print *, "ok"
end program
