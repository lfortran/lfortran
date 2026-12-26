! A scalar each iteration of a do concurrent defines before it references
! it, which an EQUIVALENCE makes share its storage with another one. It
! stays one variable for every iteration, and as nothing reads it after the
! loop, the device keeps it as a local of each thread.
program gpu_equivalence_temporary_01
implicit none
integer, parameter :: n = 64
real :: a(n), b(n), s, t
equivalence (s, t)
integer :: i
do i = 1, n
    a(i) = i
end do
do concurrent (i = 1:n)
    s = a(i) * 2
    b(i) = s + 1
end do
do i = 1, n
    if (abs(b(i) - (2*a(i) + 1)) > 1e-4) error stop 1
end do
print *, "ok"
end program
