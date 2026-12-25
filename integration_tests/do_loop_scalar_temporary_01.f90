module do_loop_scalar_temporary_01_mod
implicit none
private
public :: scaled, scaled_common, scaled_common_first, scaled_module, &
    through_pointer, through_allocatable
real(8) :: t

contains

! All iterations of a loop share the storage of the temporary `t`. With many
! uses of `t` and with automatic arrays, --fast keeps `t` in memory, where a
! vectorized loop must not read the value of another iteration.
subroutine scaled(n, x, v, dv)
integer, intent(in) :: n
real(8), intent(in) :: x(n)
real(8), intent(out) :: v(n, 12), dv(n, 12)
real(8) :: a(n), da(n), w(n), dw(n)
real(8) :: t
integer :: i
a = x
da = 10*x
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 1) = w
dv(:, 1) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 2) = w
dv(:, 2) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 3) = w
dv(:, 3) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 4) = w
dv(:, 4) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 5) = w
dv(:, 5) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 6) = w
dv(:, 6) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 7) = w
dv(:, 7) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 8) = w
dv(:, 8) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 9) = w
dv(:, 9) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 10) = w
dv(:, 10) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 11) = w
dv(:, 11) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 12) = w
dv(:, 12) = dw
end subroutine

subroutine scaled_common(n, x, v, dv)
integer, intent(in) :: n
real(8), intent(in) :: x(n)
real(8), intent(out) :: v(n, 12), dv(n, 12)
real(8) :: a(n), da(n), w(n), dw(n)
real(8) :: t, other
common /scalar_temporary/ other, t
integer :: i
a = x
da = 10*x
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 1) = w
dv(:, 1) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 2) = w
dv(:, 2) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 3) = w
dv(:, 3) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 4) = w
dv(:, 4) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 5) = w
dv(:, 5) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 6) = w
dv(:, 6) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 7) = w
dv(:, 7) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 8) = w
dv(:, 8) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 9) = w
dv(:, 9) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 10) = w
dv(:, 10) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 11) = w
dv(:, 11) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 12) = w
dv(:, 12) = dw
end subroutine

subroutine scaled_common_first(n, x, v, dv)
integer, intent(in) :: n
real(8), intent(in) :: x(n)
real(8), intent(out) :: v(n, 12), dv(n, 12)
real(8) :: a(n), da(n), w(n), dw(n)
real(8) :: t, other
common /scalar_temporary/ t, other
integer :: i
a = x
da = 10*x
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 1) = w
dv(:, 1) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 2) = w
dv(:, 2) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 3) = w
dv(:, 3) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 4) = w
dv(:, 4) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 5) = w
dv(:, 5) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 6) = w
dv(:, 6) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 7) = w
dv(:, 7) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 8) = w
dv(:, 8) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 9) = w
dv(:, 9) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 10) = w
dv(:, 10) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 11) = w
dv(:, 11) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 12) = w
dv(:, 12) = dw
end subroutine

subroutine scaled_module(n, x, v, dv)
integer, intent(in) :: n
real(8), intent(in) :: x(n)
real(8), intent(out) :: v(n, 12), dv(n, 12)
real(8) :: a(n), da(n), w(n), dw(n)
integer :: i
a = x
da = 10*x
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 1) = w
dv(:, 1) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 2) = w
dv(:, 2) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 3) = w
dv(:, 3) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 4) = w
dv(:, 4) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 5) = w
dv(:, 5) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 6) = w
dv(:, 6) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 7) = w
dv(:, 7) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 8) = w
dv(:, 8) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 9) = w
dv(:, 9) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 10) = w
dv(:, 10) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 11) = w
dv(:, 11) = dw
w = x + 1
dw = x**2
do i = 1, n
    t = w(i)
    w(i) = t*a(i)
    dw(i) = t*da(i) + dw(i)*a(i)
end do
v(:, 12) = w
dv(:, 12) = dw
end subroutine

subroutine through_pointer(n, x, w, dw)
integer, intent(in) :: n
real(8), intent(in) :: x(n)
real(8), intent(inout) :: w(n), dw(n)
real(8), pointer :: t
integer :: i
allocate(t)
do i = 1, n
    t = w(i)
    w(i) = t*x(i)
    dw(i) = t + dw(i)
end do
deallocate(t)
end subroutine

subroutine through_allocatable(n, x, w, dw)
integer, intent(in) :: n
real(8), intent(in) :: x(n)
real(8), intent(inout) :: w(n), dw(n)
real(8), allocatable :: t
integer :: i
allocate(t)
do i = 1, n
    t = w(i)
    w(i) = t*x(i)
    dw(i) = t + dw(i)
end do
end subroutine

end module

program do_loop_scalar_temporary_01
use do_loop_scalar_temporary_01_mod
implicit none
real(8), allocatable :: x(:), v(:, :), dv(:, :), w(:), dw(:)
integer :: i, n

n = 11
allocate(x(n), v(n, 12), dv(n, 12), w(n), dw(n))

do i = 1, n
    x(i) = i
end do

! The storage of the temporary: a local variable, a member of a common block,
! a module variable
call scaled(n, x, v, dv)
call check(v, dv)
call scaled_common(n, x, v, dv)
call check(v, dv)
call scaled_common_first(n, x, v, dv)
call check(v, dv)
call scaled_module(n, x, v, dv)
call check(v, dv)

w = x + 1
dw = 100
call through_pointer(n, x, w, dw)
do i = 1, n
    if (w(i) /= (i + 1)*i) error stop 3
    if (dw(i) /= i + 101) error stop 4
end do

w = x + 1
dw = 100
call through_allocatable(n, x, w, dw)
do i = 1, n
    if (w(i) /= (i + 1)*i) error stop 5
    if (dw(i) /= i + 101) error stop 6
end do

print *, "ok"

contains

! All values are small integers, so the results are exact.
subroutine check(v, dv)
real(8), intent(inout) :: v(:, :), dv(:, :)
integer :: i, k
do k = 1, 12
    do i = 1, size(v, 1)
        if (v(i, k) /= (i + 1)*i) error stop 1
        if (dv(i, k) /= (i + 1)*10*i + i**3) error stop 2
    end do
end do
v = 0
dv = 0
end subroutine

end program
