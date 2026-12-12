program do_concurrent_36
! A scalar that an iteration references before it defines it reads the
! value it had on entry to the loop, so each thread's copy of it starts
! with that value. A scalar every iteration defines before it references
! it, on every path, is a temporary of the iteration. When the loop runs
! again, the value one iteration left in the scalar the time before is the
! one the next run reads.
implicit none
integer, parameter :: n = 1000
real :: s, y(n)
integer :: j, k, z(n), t, w(n), r, it, v(2)

s = 42
y = 0
do concurrent (j = 1:n)
    if (j == 1) then
        y(1) = s
        s = 7
    end if
end do
if (y(1) /= 42) error stop 1

k = 10
do concurrent (j = 1:n)
    if (j == n) then
        z(j) = k + j
        k = 0
    else
        z(j) = j
    end if
end do
do j = 1, n - 1
    if (z(j) /= j) error stop 2
end do
if (z(n) /= n + 10) error stop 3

do concurrent (j = 1:n)
    if (mod(j, 2) == 0) then
        t = j
    else
        t = -j
    end if
    w(j) = 2*t
end do
do j = 1, n
    if (mod(j, 2) == 0 .and. w(j) /= 2*j) error stop 4
    if (mod(j, 2) /= 0 .and. w(j) /= -2*j) error stop 5
end do

r = 0
do it = 1, 2
    do concurrent (j = 1:n)
        if (j == 1) then
            v(it) = r
            r = r + 1
        end if
    end do
end do
if (v(1) /= 0 .or. v(2) /= 1) error stop 6
print *, "ok"
end program
