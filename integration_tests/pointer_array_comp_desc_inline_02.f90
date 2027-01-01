module pointer_array_comp_desc_inline_02_m
    implicit none

    type :: shelf_t
        integer :: id = 0
        character(len=5), allocatable :: labels(:)
        character(len=:), allocatable :: titles(:)
        character(len=5), allocatable :: grid(:, :)
        character(len=5), pointer :: link(:) => null()
    end type

    type(shelf_t), allocatable, target :: shelves(:)
    character(len=5), pointer :: labels(:) => null()

contains

    subroutine select_shelf(n)
        integer, intent(in) :: n
        type(shelf_t), pointer :: s
        s => shelves(n)
        labels => s%labels
    end subroutine

end module

! A character array component of an array element is not allocated yet when a
! pointer is assigned to it. The pointer is then disassociated.
program pointer_array_comp_desc_inline_02
    use pointer_array_comp_desc_inline_02_m
    implicit none
    character(len=5), target :: words(3) = ["red  ", "green", "blue "]
    character(len=5), pointer :: p(:), g(:, :)
    character(len=:), pointer :: t(:)
    type(shelf_t), pointer :: more(:)
    integer :: i

    allocate(shelves(3))

    ! module pointer, with and without an earlier target
    call select_shelf(1)
    if (associated(labels)) error stop 1
    labels => words
    call select_shelf(2)
    if (associated(labels)) error stop 2

    ! local pointers: fixed and deferred length, rank 2, pointer component
    p => words
    p => shelves(1)%labels
    if (associated(p)) error stop 3
    t => shelves(2)%titles
    if (associated(t)) error stop 4
    g => shelves(3)%grid
    if (associated(g)) error stop 5
    p => words
    p => shelves(3)%link
    if (associated(p)) error stop 6
    if (words(2) /= "green") error stop 7

    ! the target is a component as well
    shelves(1)%link => words
    shelves(1)%link => shelves(2)%labels
    if (associated(shelves(1)%link)) error stop 8

    ! allocated components, among others that are not
    allocate(shelves(2)%labels(0:1))
    shelves(2)%labels(0) = "first"
    shelves(2)%labels(1) = "last"
    do i = 1, 3
        call select_shelf(i)
        if (associated(labels) .neqv. i == 2) error stop 9
    end do
    call select_shelf(2)
    if (lbound(labels, 1) /= 0 .or. ubound(labels, 1) /= 1) error stop 10
    if (labels(0) /= "first" .or. labels(1) /= "last") error stop 11
    labels(1) = "end"
    if (shelves(2)%labels(1) /= "end") error stop 12

    allocate(character(len=7) :: shelves(3)%titles(2))
    shelves(3)%titles(2) = "seventh"
    t => shelves(3)%titles
    if (.not. associated(t)) error stop 13
    if (len(t) /= 7 .or. t(2) /= "seventh") error stop 14
    t => shelves(1)%titles
    if (associated(t)) error stop 15

    ! the component is released again
    deallocate(shelves(2)%labels)
    call select_shelf(2)
    if (associated(labels)) error stop 16

    ! elements of an allocated pointer array
    allocate(more(2))
    p => more(2)%labels
    if (associated(p)) error stop 17
    allocate(more(2)%labels(1))
    more(2)%labels(1) = "x"
    p => more(2)%labels
    if (p(1) /= "x") error stop 18
    deallocate(more)
    deallocate(shelves)
end program
