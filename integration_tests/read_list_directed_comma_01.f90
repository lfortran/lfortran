program read_list_directed_comma_01
! List-directed READ of comma-separated reals from an external file into
! a real array and into rows of a rank-2 array (#18640)
implicit none
integer :: u, ios, k
real :: a(3), b(3,3)
double precision :: d(3)

a = 0.0
open(newunit=u, file='read_list_directed_comma_01.dat', status='replace')
write(u, '(a)') '1,2,3'
rewind(u)
read(u, *, iostat=ios) a
close(u, status='delete')
print '(i0,1x,3(f6.2,1x))', ios, a
if (ios /= 0) error stop
if (any(abs(a - [1.0, 2.0, 3.0]) > 1e-6)) error stop

b = 0.0
open(newunit=u, file='read_list_directed_comma_01.dat', status='replace')
write(u, '(a)') '1,2,3'
write(u, '(a)') '4,5,6'
write(u, '(a)') '7,8,9'
write(u, '(a)') '1.5,2.5,3.5'
rewind(u)
do k = 1, 3
    read(u, *, iostat=ios) b(k,:)
    print '(i0,1x,3(f6.2,1x))', ios, b(k,:)
    if (ios /= 0) error stop
end do
d = 0.0d0
read(u, *, iostat=ios) d
close(u, status='delete')
print '(i0,1x,3(f6.2,1x))', ios, d
if (ios /= 0) error stop
if (any(abs(b(1,:) - [1.0, 2.0, 3.0]) > 1e-6)) error stop
if (any(abs(b(2,:) - [4.0, 5.0, 6.0]) > 1e-6)) error stop
if (any(abs(b(3,:) - [7.0, 8.0, 9.0]) > 1e-6)) error stop
if (any(abs(d - [1.5d0, 2.5d0, 3.5d0]) > 1d-12)) error stop
end program
