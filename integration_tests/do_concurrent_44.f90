program do_concurrent_44
! A variable that an EQUIVALENCE makes share its storage with another one
! keeps that storage in a parallel loop, as a scalar and as an array: what
! one iteration defines through one name, the program reads after the loop
! through the other.
implicit none
integer, parameter :: n = 4096
integer :: i, x, y, ta(3), tb(3), b(n)
equivalence (x, y)
equivalence (ta, tb)

x = -1
ta = -1
do concurrent (i = 1:n)
    if (i == 3) y = 7
    if (i == 5) tb(2) = 50
    b(i) = i
end do
print *, x, ta
if (x /= 7) error stop 1
if (ta(1) /= -1 .or. ta(2) /= 50 .or. ta(3) /= -1) error stop 2
if (sum(b) /= n*(n + 1)/2) error stop 3
print *, "ok"
end program
