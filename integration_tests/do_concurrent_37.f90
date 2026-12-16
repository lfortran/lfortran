program do_concurrent_37
! The index of a DO loop in the body of a DO CONCURRENT is defined by that
! loop. Only one iteration runs the loop, so the index keeps the value the
! completed loop leaves in it once the DO CONCURRENT has run.
implicit none
integer, parameter :: n = 4096
integer :: s, a(n), i, k, b(1)

s = 0
do concurrent (i = 1:n)
    a(i) = i
    if (i == 3) then
        do s = 1, 3
            a(i) = a(i) + s
        end do
    end if
end do
print *, s, a(1:4)
if (s /= 4) error stop 1
if (a(3) /= 9) error stop 2
do i = 1, n
    if (i /= 3 .and. a(i) /= i) error stop 2
end do

k = 0
b = 0
do concurrent (i = 1:1)
    do k = 1, 5
        b(i) = b(i) + k
    end do
end do
if (k /= 6) error stop 3
if (b(1) /= 15) error stop 4
print *, "ok"
end program
