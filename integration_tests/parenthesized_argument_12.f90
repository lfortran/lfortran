! The copy of a variable of a large derived type is not on the stack
module parenthesized_argument_12_module
    implicit none
    type :: grid
        real(8) :: values(100, 100, 40) = 0
        integer :: n = 0
    end type
    type, extends(grid) :: named_grid
        integer :: id = 0
    end type
    type :: node
        type(named_grid) :: grid
        type(node), pointer :: next => null()
    end type
    interface assignment(=)
        procedure copy_grid, copy_named_grid, copy_node
    end interface
    type(grid) :: grids(3)
    type(named_grid) :: named_grids(3)
    type(node), target :: nodes(3)
contains
    subroutine copy_grid(a, b)
        type(grid), intent(inout) :: a
        type(grid), intent(in) :: b
        a%n = b%n
        a%values = b%values
    end subroutine
    subroutine copy_named_grid(a, b)
        type(named_grid), intent(inout) :: a
        type(named_grid), intent(in) :: b
        a%id = b%id
        a%values = b%values
    end subroutine
    subroutine copy_node(a, b)
        type(node), intent(inout) :: a
        type(node), intent(in) :: b
        a%next => b%next
        a%grid%id = b%grid%id
    end subroutine
    subroutine rotate()
        grids(3) = grids(2)
        grids(2) = grids(1)
        grids(1) = grids(3)
    end subroutine
    subroutine rotate_named_grids()
        named_grids(3) = named_grids(2)
        named_grids(2) = named_grids(1)
        named_grids(1) = named_grids(3)
    end subroutine
    subroutine rotate_nodes()
        nodes(3) = nodes(2)
        nodes(2) = nodes(1)
        nodes(1) = nodes(3)
    end subroutine
    subroutine define(u)
        type(grid), intent(in) :: u
        integer :: n
        n = u%n
        grids(1)%n = 10
        if (u%n /= n) error stop 1
    end subroutine
end module

program parenthesized_argument_12
    use parenthesized_argument_12_module
    implicit none
    grids%n = [1, 2, 3]
    call rotate()
    if (any(grids%n /= [2, 1, 2])) error stop 2
    named_grids%id = [1, 2, 3]
    call rotate_named_grids()
    if (any(named_grids%id /= [2, 1, 2])) error stop 4
    nodes(2)%next => nodes(1)
    nodes(1)%grid%id = 1
    nodes(2)%grid%id = 2
    call rotate_nodes()
    if (nodes(1)%grid%id /= 2 .or. nodes(2)%grid%id /= 1) error stop 5
    if (.not. associated(nodes(1)%next, nodes(1))) error stop 6
    if (associated(nodes(2)%next)) error stop 7
    call define((grids(1)))
    if (grids(1)%n /= 10) error stop 3
    call define((grids(2)))
end program
