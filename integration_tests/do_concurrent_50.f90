module do_concurrent_50_m
! Parallel loops with fewer iterations than run on threads, whose variables
! get a copy in each thread on the parallel path: a scalar read after the
! loop that one iteration (or every iteration) defines, directly, under an
! IF, or through a call with an intent(out) or intent(inout) dummy; the
! index of an inner loop read after the loop; a scalar an iteration may
! read before it defines it; and a work array an iteration reads elements
! of it does not define. Each runs once directly and once from every
! iteration of an OpenMP loop, where it runs in each thread, and each in a
! procedure of its own and in a BLOCK construct, which the serial path
! runs inline instead of in a procedure of its own.
implicit none
integer, parameter :: n = 100

contains

pure subroutine set_to(v, x)
integer, intent(out) :: v
integer, intent(in) :: x
v = x
end subroutine

pure subroutine add_one(v)
integer, intent(inout) :: v
v = v + 1
end subroutine

subroutine run_all(k)
integer, intent(in) :: k
integer :: i, j, found, last, pos, got, bumped, t, a(n), c(n)
integer :: w(2)

found = -1
do concurrent (i = 1:n)
    if (i == 7 + k) found = i
end do
if (found /= 7 + k) error stop 1

last = -1
do concurrent (i = 1:n)
    last = i + k
end do
if (last < 1 + k .or. last > n + k) error stop 2

a = 0
a(20) = 42
pos = -1
do concurrent (i = 1:n)
    if (a(i) == 42) then
        pos = i + k
        c(i) = 2*pos
    else
        c(i) = 0
    end if
end do
if (pos /= 20 + k) error stop 3
if (c(20) /= 2*(20 + k) .or. c(21) /= 0) error stop 4

got = -1
bumped = 10*k
do concurrent (i = 1:n)
    if (i == 9) call set_to(got, i + k)
    if (i == 11) call add_one(bumped)
end do
if (got /= 9 + k) error stop 5
if (bumped /= 10*k + 1) error stop 6

j = -1
do concurrent (i = 1:n)
    c(i) = 0
    if (i == 5) then
        do j = 1, 3
            c(i) = c(i) + j
        end do
    end if
end do
if (j /= 4) error stop 7
if (c(5) /= 6 .or. c(6) /= 0) error stop 8

t = -1
do concurrent (i = 1:n)
    if (i > 0) t = i + k
    c(i) = t
end do
do i = 1, n
    if (c(i) /= i + k) error stop 9
end do

w(2) = 100*k
do concurrent (i = 1:n)
    w(1) = i
    c(i) = w(1) + w(2)
end do
do i = 1, n
    if (c(i) /= i + 100*k) error stop 10
end do
end subroutine

subroutine run_all_block(k)
integer, intent(in) :: k
block
    integer :: i, j, found, last, pos, got, bumped, t, a(n), c(n)
    integer :: w(2)

    found = -1
    do concurrent (i = 1:n)
        if (i == 7 + k) found = i
    end do
    if (found /= 7 + k) error stop 21

    last = -1
    do concurrent (i = 1:n)
        last = i + k
    end do
    if (last < 1 + k .or. last > n + k) error stop 22

    a = 0
    a(20) = 42
    pos = -1
    do concurrent (i = 1:n)
        if (a(i) == 42) then
            pos = i + k
            c(i) = 2*pos
        else
            c(i) = 0
        end if
    end do
    if (pos /= 20 + k) error stop 23
    if (c(20) /= 2*(20 + k) .or. c(21) /= 0) error stop 24

    got = -1
    bumped = 10*k
    do concurrent (i = 1:n)
        if (i == 9) call set_to(got, i + k)
        if (i == 11) call add_one(bumped)
    end do
    if (got /= 9 + k) error stop 25
    if (bumped /= 10*k + 1) error stop 26

    j = -1
    do concurrent (i = 1:n)
        c(i) = 0
        if (i == 5) then
            do j = 1, 3
                c(i) = c(i) + j
            end do
        end if
    end do
    if (j /= 4) error stop 27
    if (c(5) /= 6 .or. c(6) /= 0) error stop 28

    t = -1
    do concurrent (i = 1:n)
        if (i > 0) t = i + k
        c(i) = t
    end do
    do i = 1, n
        if (c(i) /= i + k) error stop 29
    end do

    w(2) = 100*k
    do concurrent (i = 1:n)
        w(1) = i
        c(i) = w(1) + w(2)
    end do
    do i = 1, n
        if (c(i) /= i + 100*k) error stop 30
    end do
end block
end subroutine

end module

program do_concurrent_50
use do_concurrent_50_m, only: run_all, run_all_block
implicit none
integer :: k
call run_all(0)
call run_all_block(0)
!$omp parallel do
do k = 1, 8
    call run_all(k)
    call run_all_block(k)
end do
!$omp end parallel do
print *, "ok"
end program
