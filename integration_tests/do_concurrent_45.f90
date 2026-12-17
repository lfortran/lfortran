program do_concurrent_45
! A variable SHARED names, which one iteration defines, is one variable for
! all iterations: the program reads the value of that iteration after the
! loop.
implicit none
type :: pair
    integer :: a, b
end type
integer, parameter :: nb = 4096
integer :: i, n, x, b(nb)
type(pair) :: p

n = nb
x = -1
p = pair(-1, -1)
do concurrent (i = 1:n) shared(x, p, b)
    if (i == 5) x = 50
    if (i == 6) p%b = 60
    b(i) = i
end do
print *, x, p%a, p%b
if (x /= 50) error stop 1
if (p%a /= -1 .or. p%b /= 60) error stop 2
if (sum(b) /= n*(n + 1)/2) error stop 3
print *, "ok"
end program
