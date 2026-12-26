! DATA null() for pointer components of a derived type, in the main program,
! in a module and in a procedure.
module data_component_06_mod
implicit none
type :: node
    integer :: a
end type
type :: links
    integer :: k
    type(node), pointer :: q
end type
type(links) :: u(2)
data u(1)%q, u(2)%q /2*null()/, u%k /2, 3/
contains

subroutine check_module()
    if (associated(u(1)%q) .or. associated(u(2)%q)) error stop
    if (u(1)%k /= 2 .or. u(2)%k /= 3) error stop
end subroutine

subroutine check_local(call_number)
    integer, intent(in) :: call_number
    type(links) :: v, x(2)
    type(node), target, save :: t = node(5)
    data v%q /null()/, v%k /2/
    data x(1)%q /null()/, x(1)%k /3/
    if (v%k /= 1 + call_number .or. x(1)%k /= 3) error stop
    if (call_number == 1) then
        if (associated(v%q) .or. associated(x(1)%q)) error stop
        v%q => t
        x(1)%q => t
    else
        if (v%q%a /= 5 .or. x(1)%q%a /= 5) error stop
    end if
    v%k = v%k + 1
end subroutine
end module

program data_component_06
use data_component_06_mod
implicit none
type(links), save :: v(2)
data v(1)%q /null()/, v(1)%k /2/
if (associated(v(1)%q) .or. v(1)%k /= 2) error stop
call check_module()
call check_local(1)
call check_local(2)
end program
