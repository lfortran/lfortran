program openmp_151
! A target construct whose teams construct holds two distribute constructs
! is not one loop nest and stays as written, and each distribute construct
! inside it becomes a loop of its own. The index of a sequential loop in
! one of them is private in the teams construct around it, whether OpenMP
! predetermines it or a private clause names it: the variable keeps the
! value it had before the construct. openmp_150 has the same without target.
implicit none
integer, parameter :: n = 4096
integer :: a(n), b(n), i, k
integer, parameter :: expected = 6*n + 3*(n*(n + 1)/2)

a = 0
b = 0
k = -3
!$omp target map(tofrom: a, b)
!$omp teams
!$omp distribute
do i = 1, n
    do k = 1, 3
        a(i) = a(i) + k + i
    end do
end do
!$omp end distribute
!$omp distribute
do i = 1, n
    b(i) = 2*a(i)
end do
!$omp end distribute
!$omp end teams
!$omp end target
if (k /= -3) error stop 1
if (sum(a) /= expected) error stop 2
if (sum(b) /= 2*expected) error stop 3

! The index of an inner do concurrent.
a = 0
b = 0
k = -3
!$omp target map(tofrom: a, b)
!$omp teams
!$omp distribute
do i = 1, n
    do concurrent (k = 1:3)
        a(i) = a(i) + k + i
    end do
end do
!$omp end distribute
!$omp distribute
do i = 1, n
    b(i) = 2*a(i)
end do
!$omp end distribute
!$omp end teams
!$omp end target
if (k /= -3) error stop 4
if (sum(a) /= expected) error stop 5
if (sum(b) /= 2*expected) error stop 6

! An index the teams construct names in a private clause.
a = 0
b = 0
k = -3
!$omp target map(tofrom: a, b)
!$omp teams private(k)
!$omp distribute
do i = 1, n
    do k = 1, 3
        a(i) = a(i) + k + i
    end do
end do
!$omp end distribute
!$omp distribute
do i = 1, n
    b(i) = 2*a(i)
end do
!$omp end distribute
!$omp end teams
!$omp end target
if (k /= -3) error stop 7
if (sum(a) /= expected) error stop 8
if (sum(b) /= 2*expected) error stop 9

print *, "ok"
end program
