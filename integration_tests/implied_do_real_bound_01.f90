program implied_do_real_bound_01
! Real start, end and increment expressions in the implied DO loop of an
! input/output list: valid in FORTRAN 77, converted to the type of the loop
! variable as for a DO loop
implicit none
real :: x(12), y(12), first, last, step
double precision :: d
integer :: i, j, m(3, 4), k(12)
character(40) :: line
real, parameter :: rlast = 6.7
real(kind(d)), parameter :: qfirst = 2.9d0

x = [(real(i), i=1,12)]
last = 4.9
write(line, "(12f4.0)") (x(i), i=1,last)
if (line /= "  1.  2.  3.  4.") error stop 1
if (i /= 5) error stop 2

first = 2.7
step = 3.2
d = 11.99d0
write(line, "(12i3)") (int(x(i)), i=first,d,step)
if (line /= "  2  5  8 11") error stop 3

! A negative increment, and a loop without iterations
step = -4.5
write(line, "(12i3)") (int(x(i)), i=d,first,step), (99, i=first,1.9), 7
if (line /= " 11  7  3  7") error stop 4

! The end is an element of an array, and an expression
x(7) = 9
write(line, "(12i3)") (i, i=8,x(7)), (i, i=1,x(2)*1.5)
if (line /= "  8  9  1  2  3") error stop 5

! Nested loops
m = reshape([(i, i=1,12)], [3, 4])
write(line, "(12i3)") ((m(i,j), i=1,first), j=2,x(3)+0.5)
if (line /= "  4  5  7  8") error stop 6

! Formatted and unformatted input
line = " 10 20 30 40"
k = 0
read(line, "(12i3)") (k(i), i=first,x(5))
if (any(k /= [0, 10, 20, 30, 40, 0, 0, 0, 0, 0, 0, 0])) error stop 7

open(10, status="scratch", form="unformatted")
write(10) (x(i), i=1,d)
rewind(10)
y = -1
read(10) (y(i), i=1,x(4)), (y(i), i=5,d)
close(10)
if (any(y(1:11) /= x(1:11))) error stop 8
if (y(12) /= -1) error stop 9

! Constant real expressions in input: the end, the increment, the start, a
! named constant, and nested loops
line = " 1 2 3 4 5 6 7 8 9101112"
k = 0
read(line, "(12i2)") (k(i), i=1,4.5)
if (i /= 5) error stop 10
if (any(k /= [1, 2, 3, 4, 0, 0, 0, 0, 0, 0, 0, 0])) error stop 11
k = 0
read(line, *) (k(i), i=1,5,2.0)
if (i /= 7) error stop 12
if (any(k /= [1, 0, 2, 0, 3, 0, 0, 0, 0, 0, 0, 0])) error stop 13
k = 0
read(line, "(12i2)") (k(i), i=3.9,rlast), (k(i), i=9.9d0,11.2d0,1.5)
if (any(k /= [0, 0, 1, 2, 3, 4, 0, 0, 5, 6, 7, 0])) error stop 14
k = 0
read(line, "(12i2)") (k(i), i=4.5,2.5,-1.5)
if (any(k /= [0, 3, 2, 1, 0, 0, 0, 0, 0, 0, 0, 0])) error stop 15
m = 0
read(line, "(12i2)") ((m(i,j), i=1,j*1.5), j=1,2.2)
if (any(m /= reshape([1, 0, 0, 2, 3, 4, 0, 0, 0, 0, 0, 0], [3, 4]))) error stop 16
m = 0
read(line, *) ((m(i,j), i=1,3,2.1), j=1,4.2)
if (any(m /= reshape([1, 0, 2, 3, 0, 4, 5, 0, 6, 7, 0, 8], [3, 4]))) error stop 17
k = 0
read(line, "(12i2)") (k(i), i=2,1.5), (k(i), i=12.0,12.9)
if (any(k(1:11) /= 0) .or. k(12) /= 1) error stop 18

open(10, status="scratch", form="unformatted")
write(10) (x(i), i=1,4.5), (x(i), i=6.0,rlast+4,2.0)
rewind(10)
y = -1
read(10) (y(i), i=1,4.5), (y(i), i=6.0,rlast+4,2.0)
close(10)
if (any(y /= [x(1:4), -1., x(6), -1., x(8), -1., x(10), -1., -1.])) error stop 19

! Constant expressions in output
write(line, "(12i3)") (i, i=1.0,3.0), (i, i=1,5,2.0), (i, i=qfirst,4)
if (line /= "  1  2  3  1  3  5  2  3  4") error stop 20
end program
