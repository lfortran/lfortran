program read_comma_field_01
! A comma ends a numeric or logical field early in a formatted READ from a
! sequential or stream file, and the next field begins after the comma. This
! is an extension that old input files use.
implicit none
integer :: u

open(newunit=u, status='scratch', form='formatted')
call check(u)
close(u)
open(newunit=u, status='scratch', form='formatted', access='stream')
call check(u)
close(u)

contains

subroutine check(u)
integer, intent(in) :: u
integer :: i(4), n, ios
real :: x(3)
complex :: z
logical :: l(3)
character(3) :: c
character(5) :: line

write(u, '(a)') '1.5,2.5,3.5', '1,2,3', '1,,3', '1,   2,    3    4', &
    '12345,6,7', 'T,F,T', '1.5,-2.5E1,+3', '12,a,c4.5,7', '1,2', '1,2', &
    '3,4', '10,2,,4', 'a,b,c'
rewind(u)

read(u, '(3f10.0)') x
if (any(x /= [1.5, 2.5, 3.5])) error stop 1
read(u, '(3i5)') i(1:3)
if (any(i(1:3) /= [1, 2, 3])) error stop 2
! Nothing between two commas is a blank field
read(u, '(3i5)') i(1:3)
if (any(i(1:3) /= [1, 0, 3])) error stop 3
! Fields with the full width and fields that a comma ends
read(u, '(4i5)') i
if (any(i /= [1, 2, 3, 4])) error stop 4
! A comma directly after the last column of a field belongs to the next field
read(u, '(3i5)') i(1:3)
if (any(i(1:3) /= [12345, 0, 6])) error stop 5
read(u, '(3l5)') l
if (.not. l(1) .or. l(2) .or. .not. l(3)) error stop 6
read(u, '(2f10.2,e9.2)') z, x(1)
if (z /= (1.5, -25.0) .or. x(1) /= 0.03) error stop 7
! A comma does not end a character field
read(u, '(i5,a3,f8.0,i5)') i(1), c, x(1), i(2)
if (i(1) /= 12 .or. c /= 'a,c' .or. x(1) /= 4.5 .or. i(2) /= 7) error stop 8
! A short record, and more items than fields in the format
read(u, '(3i5)') i(1:3)
if (any(i(1:3) /= [1, 2, 0])) error stop 9
read(u, '(2i5)') i
if (any(i /= [1, 2, 3, 4])) error stop 10
! SIZE= does not count the comma
read(u, '(i5)', advance='no', size=n) i(1)
if (i(1) /= 10 .or. n /= 2) error stop 11
read(u, '(i5)', advance='no', size=n) i(1)
if (i(1) /= 2 .or. n /= 1) error stop 12
read(u, '(i5)', advance='no', size=n) i(1)
if (i(1) /= 0 .or. n /= 0) error stop 13
read(u, '(i5)', advance='no', size=n, iostat=ios) i(1)
if (ios /= -2 .or. n /= 1) error stop 14
read(u, '(a)') line
if (line /= 'a,b,c') error stop 15
end subroutine

end program
