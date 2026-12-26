! DATA for one component of a variable whose other components have default
! initial values: null() for pointers of a derived type and of a procedure, one
! value for all elements of an array, the target of a pointer and a procedure.
module data_component_07_mod
implicit none
integer, target, save :: number = 77
type :: part
    integer :: a = 11
end type
type(part), target, save :: some_part = part(8)
abstract interface
    integer function get()
    end function
end interface
type :: arrays
    integer :: k
    type(part) :: f(2) = part(5)
    type(part) :: g(2, 2) = part(6)
    integer :: last = 9
end type
type :: targets
    integer :: k
    integer, pointer :: p => number
    type(part), pointer :: d => some_part
    procedure(get), pointer, nopass :: f => five
    integer :: last = 9
end type
type(arrays) :: a, b(2)
type(targets) :: t, u(2)
type :: nulls
    integer :: k
    type(part), pointer :: d => null()
    class(part), pointer :: c => null()
    type(part), pointer :: b(:) => null()
    procedure(get), pointer, nopass :: f => null()
end type
type(nulls) :: w
type :: plain
    integer, pointer :: q
    integer :: k
end type
type(plain) :: r
data a%k /3/, b(2)%k /4/
data t%k /3/, u(2)%k /4/
data r%q /number/, r%k /6/
data w%k /4/
contains

integer function five()
    five = 5
end function

subroutine check_module(call_number)
    integer, intent(in) :: call_number
    type(arrays) :: other
    if (a%k /= 2 + call_number .or. b(2)%k /= 4) error stop
    if (a%f(1)%a /= 5 .or. a%f(2)%a /= 5 .or. a%g(2, 2)%a /= 6) error stop
    if (b(1)%f(2)%a /= 5 .or. b(2)%g(1, 2)%a /= 6) error stop
    if (a%last /= 9 .or. b(1)%last /= 9 .or. other%last /= 9) error stop
    if (t%k /= 2 + call_number .or. u(2)%k /= 4) error stop
    if (t%p /= 77 .or. t%d%a /= 8 .or. t%f() /= 5) error stop
    if (u(1)%p /= 77 .or. u(2)%d%a /= 8 .or. u(2)%f() /= 5) error stop
    if (t%last /= 9 .or. u(1)%last /= 9) error stop
    if (r%q /= 77 .or. r%k /= 6) error stop
    if (w%k /= 4) error stop
    if (associated(w%d) .or. associated(w%c)) error stop
    if (associated(w%b) .or. associated(w%f)) error stop
    a%k = a%k + 1
    t%k = t%k + 1
end subroutine

subroutine check_local(call_number)
    integer, intent(in) :: call_number
    type(arrays) :: x
    type(targets) :: y
    type(nulls) :: z
    data x%k /3/
    data y%k /3/
    data z%k /4/
    if (x%k /= 2 + call_number .or. y%k /= 2 + call_number) error stop
    if (x%f(2)%a /= 5 .or. x%g(1, 2)%a /= 6 .or. x%last /= 9) error stop
    if (y%p /= 77 .or. y%d%a /= 8 .or. y%f() /= 5 .or. y%last /= 9) error stop
    if (z%k /= 3 + call_number) error stop
    if (call_number == 1) then
        if (associated(z%d) .or. associated(z%c)) error stop
        if (associated(z%b) .or. associated(z%f)) error stop
        z%d => some_part
        z%f => five
    else
        if (z%d%a /= 8 .or. z%f() /= 5) error stop
    end if
    x%k = x%k + 1
    y%k = y%k + 1
    z%k = z%k + 1
end subroutine
end module

program data_component_07
use data_component_07_mod
implicit none
integer :: i
do i = 1, 2
    call check_module(i)
    call check_local(i)
end do
end program
