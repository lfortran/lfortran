program read_list_directed_blank_comma_01
! List-directed READ from an external file where a value separator comma
! is preceded by blanks (#19483)
implicit none
integer :: u, ios
real :: a(2), x, y, b(9)
double precision :: d(2), dx, dy
real, parameter :: expected(9) = [0.0, -0.19435511, -0.50489172, -0.0439, &
    0.341975, 0.387425, 0.3647, 0.0, 2.0]

open(newunit=u, status='scratch')
write(u, '(a)') '1.0 , 2.0'
write(u, '(a)') '1.0 ,2.0'
write(u, '(a)') '1.0 , 2.0'
write(u, '(a)') '1.0 ,2.0'
write(u, '(a)') '1.0 , 2.0'
write(u, '(a)') '1.0 ,2.0'
write(u, '(a)') '1.0 , 2.0'
write(u, '(a)') '1.0 ,2.0'
write(u, '(a)') '0.0  -0.19435511 -0.50489172, -0.0439, 0.341975   0.387425 , 0.3647 0.0 2.0 2.0'
rewind(u)

a = -1.0
read(u, *, iostat=ios) a
if (ios /= 0) error stop
if (abs(a(1) - 1.0) > 1e-6 .or. abs(a(2) - 2.0) > 1e-6) error stop

a = -1.0
read(u, *, iostat=ios) a
if (ios /= 0) error stop
if (abs(a(1) - 1.0) > 1e-6 .or. abs(a(2) - 2.0) > 1e-6) error stop

d = -1.0d0
read(u, *, iostat=ios) d
if (ios /= 0) error stop
if (abs(d(1) - 1.0d0) > 1d-12 .or. abs(d(2) - 2.0d0) > 1d-12) error stop

d = -1.0d0
read(u, *, iostat=ios) d
if (ios /= 0) error stop
if (abs(d(1) - 1.0d0) > 1d-12 .or. abs(d(2) - 2.0d0) > 1d-12) error stop

x = -1.0; y = -1.0
read(u, *, iostat=ios) x, y
if (ios /= 0) error stop
if (abs(x - 1.0) > 1e-6 .or. abs(y - 2.0) > 1e-6) error stop

x = -1.0; y = -1.0
read(u, *, iostat=ios) x, y
if (ios /= 0) error stop
if (abs(x - 1.0) > 1e-6 .or. abs(y - 2.0) > 1e-6) error stop

dx = -1.0d0; dy = -1.0d0
read(u, *, iostat=ios) dx, dy
if (ios /= 0) error stop
if (abs(dx - 1.0d0) > 1d-12 .or. abs(dy - 2.0d0) > 1d-12) error stop

dx = -1.0d0; dy = -1.0d0
read(u, *, iostat=ios) dx, dy
if (ios /= 0) error stop
if (abs(dx - 1.0d0) > 1d-12 .or. abs(dy - 2.0d0) > 1d-12) error stop

b = -1.0
read(u, *, iostat=ios) b
if (ios /= 0) error stop
if (any(abs(b - expected) > 1e-6)) error stop

close(u)
print *, a, d, x, y, dx, dy
print *, b
end program
