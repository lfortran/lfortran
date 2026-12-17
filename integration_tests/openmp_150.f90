module openmp_150_m
implicit none
integer :: mk
end module

program openmp_150
! The index of a sequential loop inside an OpenMP construct that runs
! iterations on threads (parallel, teams, target) is private in that
! construct: the variable keeps the value it had before the construct.
use openmp_150_m, only: mk
implicit none
integer, parameter :: n = 4096, m = 96
integer :: a(n), b(n), w(m, m), i, k, hk
integer, parameter :: expected = 6*n + 3*(n*(n + 1)/2)

! Separate target, teams and distribute parallel do directives.
a = 0
k = -3
!$omp target map(tofrom: a)
!$omp teams
!$omp distribute parallel do
do i = 1, n
    do k = 1, 3
        a(i) = a(i) + k + i
    end do
end do
!$omp end distribute parallel do
!$omp end teams
!$omp end target
if (k /= -3) error stop 1
if (sum(a) /= expected) error stop 2

! A teams distribute directive, and the loop inside an IF inside a BLOCK.
a = 0
k = -3
!$omp target map(tofrom: a)
!$omp teams distribute
do i = 1, n
    block
        integer :: t
        t = i
        if (t > 0) then
            do k = 1, 3
                a(i) = a(i) + k + t
            end do
        end if
    end block
end do
!$omp end teams distribute
!$omp end target
if (k /= -3) error stop 3
if (sum(a) /= expected) error stop 4

! A map clause on the target construct does not decide the locality of
! the index in the parallel construct inside it.
a = 0
k = -3
!$omp target map(tofrom: a, k)
!$omp parallel do
do i = 1, n
    select case (mod(i, 2))
    case (0)
        do k = 1, 3
            a(i) = a(i) + k + i
        end do
    case default
        do k = 3, 1, -1
            a(i) = a(i) + k + i
        end do
    end select
end do
!$omp end parallel do
!$omp end target
if (k /= -3) error stop 5
if (sum(a) /= expected) error stop 6

! A plain parallel do, and a parallel construct around a do construct,
! with the loop inside an ASSOCIATE.
a = 0
k = -3
!$omp parallel do
do i = 1, n
    do k = 1, 3
        a(i) = a(i) + k + i
    end do
end do
!$omp end parallel do
if (k /= -3) error stop 7
if (sum(a) /= expected) error stop 8

a = 0
k = -3
!$omp parallel
!$omp do
do i = 1, n
    associate (m => i)
        do k = 1, 3
            a(i) = a(i) + k + m
        end do
    end associate
end do
!$omp end do
!$omp end parallel
if (k /= -3) error stop 9
if (sum(a) /= expected) error stop 10

! A module variable, a dummy argument and a host-associated variable.
a = 0
mk = -3
!$omp target map(tofrom: a)
!$omp teams
!$omp distribute parallel do
do i = 1, n
    do mk = 1, 3
        a(i) = a(i) + mk + i
    end do
end do
!$omp end distribute parallel do
!$omp end teams
!$omp end target
if (mk /= -3) error stop 11
if (sum(a) /= expected) error stop 12

a = 0
k = -3
call dummy_index(k, a)
if (k /= -3) error stop 13
if (sum(a) /= expected) error stop 14

a = 0
hk = -3
call host_index()
if (hk /= -3) error stop 15
if (sum(a) /= expected) error stop 16

! A local of a BLOCK in the body is the iteration's own; the variable of
! the same name outside keeps its value as well.
a = 0
k = -3
!$omp target map(tofrom: a)
!$omp teams
!$omp distribute parallel do
do i = 1, n
    block
        integer :: k
        do k = 1, 3
            a(i) = a(i) + k + i
        end do
    end block
end do
!$omp end distribute parallel do
!$omp end teams
!$omp end target
if (k /= -3) error stop 17
if (sum(a) /= expected) error stop 18

! An index the construct names in a private clause is private.
a = 0
k = -3
!$omp target map(tofrom: a)
!$omp teams
!$omp distribute parallel do private(k)
do i = 1, n
    do k = 1, 3
        a(i) = a(i) + k + i
    end do
end do
!$omp end distribute parallel do
!$omp end teams
!$omp end target
if (k /= -3) error stop 19
if (sum(a) /= expected) error stop 20

! A loop the construct is associated with (collapse) whose bounds read the
! index of the loop around it: it stays a loop of each iteration, and its
! index is private as that of every associated loop.
w = 0
k = -3
!$omp target map(tofrom: w)
!$omp teams
!$omp distribute parallel do collapse(2)
do i = 1, m
    do k = i, m
        w(k, i) = k + i
    end do
end do
!$omp end distribute parallel do
!$omp end teams
!$omp end target
if (k /= -3) error stop 21
if (sum(w) /= m*(m + 1)*(m + 1)/2) error stop 22

! A teams construct holding two distribute constructs is not one loop nest
! and stays as written, and each distribute construct inside it becomes a
! loop of its own: the index of a sequential loop in one of them is private
! in the teams construct around it. openmp_151 has the same inside target.
a = 0
b = 0
k = -3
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
if (k /= -3) error stop 23
if (sum(a) /= expected) error stop 24
if (sum(b) /= 2*expected) error stop 25

! An index the teams construct names in a private clause is private there.
a = 0
b = 0
k = -3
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
if (k /= -3) error stop 26
if (sum(a) /= expected) error stop 27
if (sum(b) /= 2*expected) error stop 28

print *, "ok"

contains

    subroutine dummy_index(k, a)
    integer, intent(inout) :: k, a(:)
    integer :: i
    !$omp target map(tofrom: a)
    !$omp teams
    !$omp distribute parallel do
    do i = 1, size(a)
        do k = 1, 3
            a(i) = a(i) + k + i
        end do
    end do
    !$omp end distribute parallel do
    !$omp end teams
    !$omp end target
    end subroutine

    subroutine host_index()
    integer :: i
    !$omp target map(tofrom: a)
    !$omp teams
    !$omp distribute parallel do
    do i = 1, n
        do hk = 1, 3
            a(i) = a(i) + hk + i
        end do
    end do
    !$omp end distribute parallel do
    !$omp end teams
    !$omp end target
    end subroutine

end program
