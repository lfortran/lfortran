program read_item_order_05
! A subscript passes a component of an array, which earlier items of the READ
! define, to a function: the function gets the new values, and no temporary for
! its argument is copied back over them
implicit none
type :: item_t
    integer :: id = 0
    integer :: n = 1
end type
type(item_t) :: a(2)
real :: y(9) = 0
integer :: u
character(10) :: line = "2 5 7.5"
read(line, *) a(1)%n, a(2)%n, y(total(a%n))
if (any(a%n /= [2, 5]) .or. any(a%id /= 0)) error stop 1
if (y(7) /= 7.5 .or. count(y /= 0) /= 1) error stop 2
open(newunit=u, form="unformatted", status="scratch")
write(u) 3, 1, 2.5
rewind(u)
read(u) a(1)%n, a(2)%n, y(total(a%n))
if (any(a%n /= [3, 1]) .or. y(4) /= 2.5) error stop 3
close(u)
contains
    integer function total(v)
        integer :: v(:)
        total = min(sum(v), 9)
    end function
end program
