program namelist_59
! A namelist WRITE has enough digits for a READ to give back the same values
implicit none
integer, parameter :: n = 2000
real(4) :: x(n), x0(n)
real(8) :: y(n), y0(n)
complex(4) :: z(n), z0(n)
complex(8) :: w(n), w0(n)
integer :: i, u
namelist /group/ x, y, z, w

do i = 1, n
    x0(i) = 135.9 * 1.37**(modulo(i, 100) - 50) / (i + 0.3)
    y0(i) = 135.9d0 * 1.37d0**(modulo(i, 100) - 50) / (i + 0.3d0)
end do
x0(1) = 135.9
x0(2) = -0.65
x0(3) = huge(x0)
x0(4) = tiny(x0)
y0(3) = huge(y0)
z0 = cmplx(x0, -x0(n:1:-1), 4)
w0 = cmplx(y0, -y0(n:1:-1), 8)

x = x0; y = y0; z = z0; w = w0
open(newunit=u, status="scratch")
write(u, nml=group)
rewind(u)
x = 0; y = 0; z = 0; w = 0
read(u, nml=group)
if (any(x /= x0)) error stop 1
if (any(y /= y0)) error stop 2
if (any(z /= z0)) error stop 3
if (any(w /= w0)) error stop 4
close(u)
print *, "ok"
end program
