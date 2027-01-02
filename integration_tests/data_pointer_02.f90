! As data_pointer_01, for pointers that GFortran 16.2 does not accept in a
! DATA statement: deferred character length, derived types with default
! initialization and polymorphic pointers (#22148).
module data_pointer_02_m
implicit none
type :: node
    integer :: value = 4
end type
contains
    subroutine visit(call_number)
        integer, intent(in) :: call_number
        character(:), pointer :: text
        type(node), pointer :: list
        class(node), pointer :: object
        character(5), target, save :: text_target = 'hello'
        type(node), target, save :: node_target
        data text /null()/, list, object /null(), null()/
        if (associated(text) .neqv. call_number > 1) error stop 1
        if (associated(list) .neqv. call_number > 1) error stop 2
        if (associated(object) .neqv. call_number > 1) error stop 3
        if (call_number > 1) then
            if (len(text) /= 5) error stop 4
            if (text /= 'hello') error stop 5
            if (list%value /= 4 .or. object%value /= 4) error stop 6
        end if
        text => text_target
        list => node_target
        object => node_target
    end subroutine
end module

program data_pointer_02
use data_pointer_02_m, only: visit
implicit none
integer :: i
do i = 1, 3
    call visit(i)
end do
end program
