program do_concurrent_38
! An array an iteration uses as a temporary without defining all of it
! before it references it -- here one element of it, read through a
! subscript that is not a constant -- is still a temporary of the
! iteration: each thread has a copy of its own, which starts with the
! value the array had on entry to the loop.
implicit none
integer, parameter :: n = 200000
integer :: w(2), i, m, k, nbad
integer, allocatable :: a(:)
allocate(a(n))
m = 1
w = -1
do concurrent (i = 1:n)
    w(1) = i
    do k = 1, 50
        w(m) = w(m) + 1
    end do
    a(i) = w(m) + w(2)
end do
nbad = 0
do i = 1, n
    if (a(i) /= i + 49) nbad = nbad + 1
end do
print *, "wrong elements:", nbad
if (nbad /= 0) error stop 1
print *, "ok"
end program
