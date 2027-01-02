! A saved pointer of a procedure is disassociated before the first call when
! it is initialized with null(), and keeps its target between calls.
program pointer_save_01
implicit none
type :: node
    integer :: value
end type
integer :: i
integer, pointer :: of_program => null()
if (associated(of_program)) error stop 1
do i = 1, 3
    call visit(i)
    call disturb(i)
end do
contains
    subroutine visit(call_number)
        integer, intent(in) :: call_number
        integer, pointer, save :: a => null()
        real(8), pointer, save :: x => null()
        type(node), pointer, save :: list => null()
        integer, pointer, save :: row(:) => null()
        type(node), pointer, save :: nodes(:) => null()
        if (associated(a) .neqv. call_number > 1) error stop 2
        if (associated(x) .neqv. call_number > 1) error stop 3
        if (associated(list) .neqv. call_number > 1) error stop 4
        if (associated(row) .neqv. call_number > 1) error stop 5
        if (associated(nodes) .neqv. call_number > 1) error stop 6
        if (call_number == 1) then
            allocate(a)
            a = 3
            allocate(x)
            allocate(list)
            allocate(row(2))
            row(1) = 7
            row(2) = 8
            allocate(nodes(2))
        end if
        if (row(1) /= 7 .or. row(2) /= 8) error stop 7
        if (call_number == 3) deallocate(a, x, list, row, nodes)
    end subroutine

    ! Overwrites the stack that the previous call used
    subroutine disturb(k)
        integer, intent(in) :: k
        integer :: work(100), j
        do j = 1, 100
            work(j) = j + k
        end do
        if (work(100) /= 100 + k) error stop 8
    end subroutine
end program
