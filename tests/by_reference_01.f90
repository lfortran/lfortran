! Which actual arguments are passed by reference (`by_reference` of `call_arg`
! in ASR) and which ones by value: the cases that call_arg.md lists.
module by_reference_01_m
implicit none
type :: t
    integer :: n = 1
contains
    procedure :: method
end type
interface operator(.op.)
    module procedure op
end interface
interface assignment(=)
    module procedure assign
end interface
abstract interface
    integer function func(a)
    integer, intent(in) :: a
    end function
end interface
integer, target :: tgt = 1
contains

integer function op(l, r)
integer, intent(in) :: l, r
op = l + r
end function

subroutine assign(l, r)
type(t), intent(out) :: l
type(t), intent(in) :: r
l%n = r%n
end subroutine

subroutine method(self)
class(t), intent(in) :: self
end subroutine

subroutine f(a)
integer, intent(in), optional :: a
end subroutine

subroutine f_array(a)
integer, intent(in) :: a(:)
end subroutine

elemental subroutine f_elemental(a)
integer, intent(inout) :: a
a = a + 1
end subroutine

subroutine f_string(a)
character(*), intent(in) :: a
end subroutine

subroutine f_real(a)
real, intent(in) :: a
end subroutine

subroutine f_type(a)
type(t), intent(in) :: a
end subroutine

subroutine f_value(a)
integer, value :: a
end subroutine

elemental subroutine f_elemental_value(a, b)
integer, value :: a
integer, intent(out) :: b
b = a
end subroutine

subroutine f_pointer(a)
integer, pointer, intent(in) :: a
end subroutine

subroutine f_procedure(a)
procedure(func) :: a
end subroutine

subroutine f_procedure_pointer(a)
procedure(func), pointer, intent(in) :: a
end subroutine

integer function g(a)
integer, intent(in) :: a
g = a
end function

function get_pointer() result(r)
integer, pointer :: r
r => tgt
end function
end module

subroutine by_reference(x, arr, s, str, z, al, p, proc_ptr, k)
use by_reference_01_m
implicit none
integer :: x, arr(5), k
type(t) :: s
character(5) :: str
complex :: z
integer, allocatable :: al
integer, pointer :: p
procedure(func), pointer :: proc_ptr
call f(x)
call f_array(arr)
call f(arr(2))
call f_array(arr(2:3))
call f_array(arr(1:5:2))
call f(s%n)
call f_string(str(1:3))
call f_real(z%re)
call f(al)
call f(p)
call f_pointer(p)
call f(get_pointer())
call s%method()
k = x .op. k
call f_elemental(arr([1, 3]))
call f_elemental_value(arr, arr)
call f_procedure_pointer(proc_ptr)
end subroutine

subroutine by_value(x, arr, s, s2, str, k)
use by_reference_01_m
implicit none
integer, parameter :: n = 5
integer :: x, arr(5), k
type(t) :: s, s2
character(5) :: str
! `value` is a variable
call f((x))
call f((arr(2)))
call f_array((arr))
call f_array((arr(2:3)))
call f_elemental_value((arr(2:3)), arr(1:2)) ! the first one only
call f((s%n))
call f_type((s))
call f_string((str(1:3)))
k = (x) .op. (k)
s2 = s ! `s` only
call f_value(x)
call f_elemental_value(x, k)
call f_array(arr([1, 3]))
! `value` is not a variable
call f(5)
call f(n)
call f(x + 1)
call f_real(real(x))
call f(g(5))
call f_array([1, 2, 3])
call f_type(t(1))
call f_pointer(null())
call f_procedure(g)
call f()
end subroutine
