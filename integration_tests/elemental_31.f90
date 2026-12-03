module elemental_31_m
implicit none
type :: item
    integer :: code = 0
contains
    procedure :: price => item_price
    procedure :: add => item_add
    procedure :: name => item_name
    procedure :: plus => item_plus
    generic :: cost => price
    generic :: operator(+) => plus
end type
type, extends(item) :: book
    integer :: pages = 0
contains
    procedure :: price => book_price
    procedure :: add => book_add
    procedure :: name => book_name
    procedure :: plus => book_plus
end type
type :: box
    class(item), allocatable :: v(:)
end type
contains
elemental integer function item_price(self)
    class(item), intent(in) :: self
    item_price = -1
end function
elemental integer function book_price(self)
    class(book), intent(in) :: self
    book_price = self%pages
end function
elemental integer function item_add(self, k)
    class(item), intent(in) :: self
    integer, intent(in) :: k
    item_add = -k
end function
elemental integer function book_add(self, k)
    class(book), intent(in) :: self
    integer, intent(in) :: k
    book_add = self%pages + k
end function
elemental function item_name(self) result(r)
    class(item), intent(in) :: self
    character(len=4) :: r
    r = "item"
end function
elemental function book_name(self) result(r)
    class(book), intent(in) :: self
    character(len=4) :: r
    r = "book"
end function
elemental integer function item_plus(self, k)
    class(item), intent(in) :: self
    integer, intent(in) :: k
    item_plus = -k
end function
elemental integer function book_plus(self, k)
    class(book), intent(in) :: self
    integer, intent(in) :: k
    book_plus = self%pages + k
end function
subroutine check_dummy(x, n)
    integer, intent(in) :: n
    class(item), intent(in) :: x(:)
    if (any(x(2:3)%price() /= [200, 300])) error stop 21
    if (sum(x(n-1:n)%price()) /= 700) error stop 22
end subroutine
end module

program elemental_31
use elemental_31_m
implicit none
class(item), allocatable, target :: s(:)
class(item), allocatable :: t(:, :)
class(item), pointer :: p(:)
type(box) :: bx
integer :: w(2), i
character(len=10) :: line

allocate(s(4), source=[book(1, 100), book(2, 200), book(3, 300), book(4, 400)])

! The call is the whole right-hand side or reads the whole array
if (any(s%price() /= [100, 200, 300, 400])) error stop 1
w = s(2:3)%price()
if (any(w /= [200, 300])) error stop 2

! The call on a section is part of a larger expression
if (any(s(2:3)%price() /= [200, 300])) error stop 3
if (sum(s(2:3)%price()) /= 500) error stop 4
if (maxval(s(2:3)%price() + 1) /= 301) error stop 5
if (any(s(4:1:-1)%price() /= [400, 300, 200, 100])) error stop 6
if (any(s(1:4:2)%price() /= [100, 300])) error stop 7
if (any([s(2:3)%price(), 5] /= [200, 300, 5])) error stop 8
if (any(s(2:3)%price() * s(1:2)%price() /= [20000, 60000])) error stop 9
write(line, '(2i5)') s(2:3)%price()
if (line /= "  200  300") error stop 10

! More arguments, a generic binding, a defined operator, other result types
if (any(s(2:3)%add(10) /= [210, 310])) error stop 11
if (any(s(2:3)%add([10, 20]) /= [210, 320])) error stop 12
if (any(s(2:3)%add(s(1:2)%price()) /= [300, 500])) error stop 13
if (any(s(2:3)%cost() /= [200, 300])) error stop 14
if (any(s(2:3) + 1 /= [201, 301])) error stop 15
if (any(s(2:3)%name() /= "book")) error stop 16

! Sections whose bounds change in a loop
do i = 1, 3
    if (sum(s(i:i+1)%price()) /= 100*(2*i + 1)) error stop 17
end do

! Pointer, dummy argument, rank 2 and component sections
p => s
if (any(p(2:3)%price() /= [200, 300])) error stop 18
p => s(2:4)
if (any(p(1:2)%price() /= [200, 300])) error stop 19
call check_dummy(s, 4)
allocate(t(2, 2), source=reshape([book(1, 100), book(2, 200), book(3, 300), &
    book(4, 400)], [2, 2]))
if (any(t(2, :)%price() /= [200, 400])) error stop 23
if (any(sum(t(1:2, 1:2)%price(), dim=1) /= [300, 700])) error stop 24
allocate(bx%v(4), source=s)
if (any(bx%v(2:3)%price() /= [200, 300])) error stop 25

! The call is copied into a FORALL or a declaration
w = 0
forall (i = 1:2) w(i) = sum(s(i:i+1)%price())
if (any(w /= [300, 500])) error stop 26
call check_declaration(s, 3)

print *, "OK"

contains

subroutine check_declaration(x, n)
    class(item), intent(in) :: x(:)
    integer, intent(in) :: n
    integer :: a(sum(x(n-1:n)%price())/100)
    character(len=maxval(x(1:n)%add(1))/100) :: c
    if (size(a) /= 5) error stop 27
    if (len(c) /= 3) error stop 28
end subroutine

end program
