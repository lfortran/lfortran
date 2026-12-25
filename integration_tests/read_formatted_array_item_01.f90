! An array item that I editing starts and G editing continues is read into its
! own elements, also after the parts of a complex array item
program read_formatted_array_item_01
implicit none
type t
    complex :: c(1)
    integer :: w(2)
    integer :: guard
end type
type(t) :: v
integer :: a(4)
character(16) :: lines(2)

lines(1) = "  1  2  3  4"
a = -1
read(lines(1), "(i3,g3.0,i3,g3.0)") a
if (any(a /= [1, 2, 3, 4])) error stop 1

! Hexadecimal editing of a real item is an extension
lines(1) = "3F800000C0000000"
lines(2) = "  1  2"
v%c = (-1, -1)
v%w = -1
v%guard = -1
read(lines, "(z8,z8/i3,g3.0)") v%c, v%w
if (real(v%c(1)) /= 1 .or. aimag(v%c(1)) /= -2) error stop 2
if (any(v%w /= [1, 2])) error stop 3
if (v%guard /= -1) error stop 4
print *, "ok"
end program
