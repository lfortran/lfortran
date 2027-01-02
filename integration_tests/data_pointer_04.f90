! As data_pointer_03, for array pointers that GFortran 16.2 does not accept
! in a DATA statement: deferred character length and derived types with default
! initialization (#22149). The scalar pointers of the module have worked before.
module data_pointer_04_m
implicit none
type :: node
    integer :: value = 4
end type
type(node), pointer :: module_list
class(node), pointer :: module_object
character(:), pointer :: module_text
data module_list, module_object, module_text /3*null()/
contains
    subroutine visit(call_number)
        integer, intent(in) :: call_number
        character(:), pointer :: text(:)
        type(node), pointer :: list(:)
        character(5), target, save :: text_target(2) = 'hello'
        type(node), target, save :: node_target(3)
        data text, list /2*null()/
        if (associated(text) .neqv. call_number > 1) error stop 1
        if (associated(list) .neqv. call_number > 1) error stop 2
        if (call_number > 1) then
            if (len(text) /= 5 .or. size(text) /= 2) error stop 3
            if (any(text /= 'hello')) error stop 4
            if (size(list) /= 3 .or. any(list%value /= [4, 5, 6])) error stop 5
        end if
        text => text_target
        node_target(2)%value = 5
        node_target(3)%value = 6
        list => node_target
    end subroutine
end module

program data_pointer_04
use data_pointer_04_m, only: visit, module_list, module_object, module_text
implicit none
integer :: i
if (associated(module_list) .or. associated(module_object)) error stop 6
if (associated(module_text)) error stop 7
do i = 1, 3
    call visit(i)
end do
end program
