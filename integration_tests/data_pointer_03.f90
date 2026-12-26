! DATA gives an array pointer its initial association: null() is one value
! for the whole pointer (#22149). The elements of `row_target` are equal because
! GFortran 15.3 reads each element of such a pointer as the first one.
! data_pointer_04 has different elements.
module data_pointer_03_m
implicit none
integer, pointer :: of_module(:)
data of_module /null()/
contains
    subroutine visit(call_number)
        integer, intent(in) :: call_number
        integer, pointer :: row(:), other(:)
        real, pointer :: table(:, :), scalar
        character(3), pointer :: words(:)
        integer, pointer :: shared(:)
        integer :: fixed(2)
        integer, target, save :: row_target(3) = 7
        integer, target, save :: shared_target(3) = [1, 2, 3]
        real, target, save :: table_target(2, 3) = 1.5
        character(3), target, save :: words_target(2) = 'abc'
        common /data_pointer_03_block/ shared
        data row /null()/
        data table, scalar, words /3*null()/
        data other, fixed /null(), 5, 6/
        data shared /null()/
        if (associated(other)) error stop 1
        if (any(fixed /= [5, 6])) error stop 2
        if (associated(scalar)) error stop 3
        if (associated(row) .neqv. call_number > 1) error stop 4
        if (associated(table) .neqv. call_number > 1) error stop 5
        if (associated(words) .neqv. call_number > 1) error stop 6
        if (associated(shared) .neqv. call_number > 1) error stop 7
        if (call_number > 1) then
            if (size(row) /= 3 .or. any(row /= 7)) error stop 8
            if (any(shape(table) /= [2, 3])) error stop 9
            if (any(abs(table - 1.5) > 1e-6)) error stop 10
            if (any(words /= 'abc')) error stop 11
            if (any(shared /= [2, 3])) error stop 12
        end if
        row => row_target
        table => table_target
        words => words_target
        shared => shared_target(2:3)
    end subroutine
end module

program data_pointer_03
use data_pointer_03_m, only: visit, of_module
implicit none
integer, pointer :: of_program(:)
integer :: i
data of_program /null()/
if (associated(of_module) .or. associated(of_program)) error stop 13
do i = 1, 3
    call visit(i)
end do
allocate(of_module(2))
of_module = 4
if (sum(of_module) /= 8) error stop 14
deallocate(of_module)
end program
