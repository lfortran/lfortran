program openmp_nested_construct_01
! Constructs nested in BLOCK, ASSOCIATE, SELECT CASE and DO WHILE inside a
! worksharing loop, and constructs in an internal procedure called from a
! region. They used to be lowered only if the name of the program sorted
! before that of the procedure created for the region.
implicit none
integer, parameter :: n = 2000
integer :: i, j, k, s, shares, a(n), y(4, n)
integer, target :: x(4)
integer, pointer :: p(:)

s = 0
!$omp parallel do num_threads(4)
do i = 1, n
    block
        integer :: one
        one = 1
        !$omp critical
        s = s + one
        !$omp end critical
    end block
end do
!$omp end parallel do
if (s /= n) error stop 1

s = 0
!$omp parallel do num_threads(4) private(k) schedule(dynamic, 3)
do i = 1, n
    k = 0
    do while (k < 1)
        k = k + 1
        !$omp critical
        s = s + 1
        !$omp end critical
    end do
end do
!$omp end parallel do
if (s /= n) error stop 2

s = 0
!$omp parallel do num_threads(4)
do i = 1, n
    select case (mod(i, 2))
    case (0)
        !$omp critical (update)
        s = s + 1
        !$omp end critical (update)
    case default
        associate (two => 2)
            if (i > 0) then
                !$omp critical (update)
                s = s + two
                !$omp end critical (update)
            end if
        end associate
    end select
end do
!$omp end parallel do
if (s /= 3*n/2) error stop 3

! Tasks
a = 0
!$omp parallel do num_threads(4)
do i = 1, n
    block
        !$omp task firstprivate(i) shared(a)
        a(i) = i
        !$omp end task
        !$omp taskwait
    end block
end do
!$omp end parallel do
if (sum(a) /= n*(n + 1)/2) error stop 4

! A nested region that reads a shared pointer
x = [1, 2, 3, 4]
p => x
y = 0
!$omp parallel num_threads(4)
!$omp do
do i = 1, n
    select case (mod(i, 2))
    case (0)
        !$omp parallel do num_threads(2)
        do j = 1, 4
            y(j, i) = p(j) + i
        end do
        !$omp end parallel do
    case default
        y(:, i) = -1
    end select
end do
!$omp end do
!$omp end parallel
do i = 1, n
    do j = 1, 4
        if (mod(i, 2) == 0) then
            if (y(j, i) /= j + i) error stop 5
        else
            if (y(j, i) /= -1) error stop 6
        end if
    end do
end do

! A nested region in a loop with a reduction
s = 0
!$omp parallel do num_threads(4) reduction(+:s)
do i = 1, n
    block
        !$omp parallel do num_threads(2)
        do j = 1, 4
            y(j, i) = j
        end do
        !$omp end parallel do
    end block
    s = s + 1
end do
!$omp end parallel do
if (s /= n) error stop 7
if (sum(y) /= 10*n) error stop 8

s = 0
shares = 0
call run()
if (s /= n) error stop 9
if (shares /= n/2) error stop 10
print *, "ok"

contains

subroutine run()
    integer :: i
    !$omp parallel do num_threads(4)
    do i = 1, n
        call update()
    end do
    !$omp end parallel do
    !$omp parallel num_threads(4)
    call work()
    !$omp end parallel
end subroutine

! These sort after `run`, so they are copied for its region before their own
! constructs are lowered.
subroutine update()
    !$omp critical
    s = s + 1
    !$omp end critical
end subroutine

subroutine work()
    integer :: i
    !$omp do
    do i = 1, n/2
        !$omp atomic
        shares = shares + 1
    end do
    !$omp end do
end subroutine
end program
