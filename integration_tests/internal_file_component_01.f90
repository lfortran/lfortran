module internal_file_component_01_mod
implicit none

type :: item
    integer :: before = 1
    character(6) :: c = "abcdef"
    integer :: after = 2
end type

contains

subroutine read_dummy(a, v)
type(item), intent(in) :: a(:)
integer, intent(out) :: v(:)
associate (q => a%c)
    read (q, "(i6)") v
end associate
end subroutine

subroutine check(a, expected)
type(item), intent(in) :: a(:)
character(*), intent(in) :: expected(:)
integer :: i
if (size(a) /= size(expected)) error stop "size"
do i = 1, size(a)
    if (a(i)%c /= expected(i)) error stop "value"
    if (a(i)%before /= 1 .or. a(i)%after /= 2) error stop "neighbour"
end do
end subroutine

end module

program internal_file_component_01
! A character component of an array of derived type as an internal file and as
! a format, also through an associate name
use internal_file_component_01_mod
implicit none
type(item) :: a(3), b(5)
type(item), allocatable :: h(:)
integer :: i, v(3)

! WRITE: one record for each element
write (a%c, "(i3)") 5, 6, 7
call check(a, ["  5   ", "  6   ", "  7   "])
write (a(2:3)%c, "(i4)") 11, 12
call check(a, ["  5   ", "  11  ", "  12  "])
write (b(5:1:-2)%c, "(a)") "five", "three", "one"
call check(b, ["one   ", "abcdef", "three ", "abcdef", "five  "])
write (a(3:3)%c, "(i2)") 9
call check(a, ["  5   ", "  11  ", " 9    "])
write (a(1:2)%c, "(i3)", iostat=i) 1, 2, 3
if (i == 0) error stop 1

! READ
write (a%c, "(i6)") 123, 234, 345
read (a%c, "(i6)") v
if (any(v /= [123, 234, 345])) error stop 2
v = 0
read (a(2:3)%c, *) v(1:2)
if (any(v /= [234, 345, 0])) error stop 3
call read_dummy(a, v)
if (any(v /= [123, 234, 345])) error stop 4
allocate(h(0:2))
write (h%c, "(i2)") (10 * i, i = 1, 3)
call check(h, ["10    ", "20    ", "30    "])
read (h%c, *) v
if (any(v /= [10, 20, 30])) error stop 5

! An associate name
associate (q => a%c)
    read (q, "(i6)") v(1)
    if (v(1) /= 123) error stop 6
    read (q(2:3), "(i6)") v(1:2)
    if (any(v(1:2) /= [234, 345])) error stop 7
    write (q, "(i3)") 7, 8, 9
    call check(a, ["  7   ", "  8   ", "  9   "])
    write (q(3:2:-1), "(i3)") 1, 2
    write (q(1), "(a)") "scalar"
end associate
call check(a, ["scalar", "  2   ", "  1   "])

! A format
a(1)%c = "(i4)"
write (*, a(1)%c) 1
print a(1:1)%c, 2
associate (q => a(1:1)%c)
    print q, 3
end associate
end program
