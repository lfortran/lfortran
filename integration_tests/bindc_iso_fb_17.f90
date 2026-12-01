program bindc_iso_fb_17
! The C descriptor of a nonallocatable nonpointer bind(c) dummy has lower
! bounds 0, whatever the lower bounds of the actual argument are. A pointer
! or allocatable dummy keeps the lower bounds of the actual argument.
use iso_c_binding, only: c_int, c_char
implicit none

interface
    ! The lower bound of dimension dim (0-based) of x, or -100 when x does
    ! not have the given rank, extent of that dimension and first element
    integer(c_int) function lb_shape(x, r, dim, extent, first) bind(c, name="lb_int")
    import :: c_int
    integer(c_int), intent(in) :: x(:)
    integer(c_int), value :: r, dim, extent, first
    end function

    integer(c_int) function lb_rank(x, r, dim, extent, first) bind(c, name="lb_int")
    import :: c_int
    integer(c_int), intent(in) :: x(..)
    integer(c_int), value :: r, dim, extent, first
    end function

    integer(c_int) function lb_shape2(x, r, dim, extent, first) bind(c, name="lb_int")
    import :: c_int
    integer(c_int), intent(in) :: x(:, :)
    integer(c_int), value :: r, dim, extent, first
    end function

    integer(c_int) function lb_opt(x, r, dim, extent, first) bind(c, name="lb_int")
    import :: c_int
    integer(c_int), intent(in), optional :: x(:)
    integer(c_int), value :: r, dim, extent, first
    end function

    integer(c_int) function lb_pointer(x, r, dim, extent, first) bind(c, name="lb_int")
    import :: c_int
    integer(c_int), pointer, intent(in) :: x(:)
    integer(c_int), value :: r, dim, extent, first
    end function

    integer(c_int) function lb_allocatable(x, r, dim, extent, first) bind(c, name="lb_int")
    import :: c_int
    integer(c_int), allocatable, intent(in) :: x(:)
    integer(c_int), value :: r, dim, extent, first
    end function

    integer(c_int) function lb_char(x, extent) bind(c)
    import :: c_int, c_char
    character(kind=c_char, len=*), intent(in) :: x(:)
    integer(c_int), value :: extent
    end function
end interface

integer(c_int), target :: a(4), b(2:5)
integer(c_int) :: m(0:1, 3)
integer(c_int), allocatable :: c(:)
integer(c_int), pointer :: p(:)
character(kind=c_char, len=2) :: s(2:4)
integer :: i

a = [1, 2, 3, 4]
b = [5, 6, 7, 8]
allocate(c(3:6))
c = [9, 10, 11, 12]
m = reshape([(i, i = 1, 6)], [2, 3])
p(7:) => b
s = "ab"

! whole arrays
if (lb_shape(a, 1, 0, 4, 1) /= 0) error stop 1
if (lb_rank(a, 1, 0, 4, 1) /= 0) error stop 2
if (lb_shape(b, 1, 0, 4, 5) /= 0) error stop 3
if (lb_rank(b, 1, 0, 4, 5) /= 0) error stop 4
if (lb_shape(c, 1, 0, 4, 9) /= 0) error stop 5
if (lb_rank(c, 1, 0, 4, 9) /= 0) error stop 6
if (lb_shape(p, 1, 0, 4, 5) /= 0) error stop 7
if (lb_rank(p, 1, 0, 4, 5) /= 0) error stop 8

! rank 2
if (lb_shape2(m, 2, 0, 2, 1) /= 0) error stop 9
if (lb_shape2(m, 2, 1, 3, 1) /= 0) error stop 10
if (lb_rank(m, 2, 0, 2, 1) /= 0) error stop 11
if (lb_rank(m, 2, 1, 3, 1) /= 0) error stop 12

! array sections and optional dummies
if (lb_shape(b(3:5:2), 1, 0, 2, 6) /= 0) error stop 13
if (lb_rank(c(4:5), 1, 0, 2, 10) /= 0) error stop 14
if (lb_opt(b, 1, 0, 4, 5) /= 0) error stop 15
if (lb_char(s, 3) /= 0) error stop 16

! pointer and allocatable dummies keep the lower bounds of the actual
if (lb_pointer(p, 1, 0, 4, 5) /= 7) error stop 17
if (lb_allocatable(c, 1, 0, 4, 9) /= 3) error stop 18

print *, "ok"
end program
