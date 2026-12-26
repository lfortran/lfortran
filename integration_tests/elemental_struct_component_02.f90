! Allocation on assignment from an elemental function of a component of an
! explicit-shape array of derived type
module elemental_struct_component_02_mod
    implicit none

    type :: node_t
        integer :: id
        integer :: links(2)
    end type
contains
    elemental integer function next(i)
        integer, intent(in) :: i
        next = i + 1
    end function

    subroutine check(n, nodes)
        integer, intent(in) :: n
        type(node_t), intent(in) :: nodes(n)
        type(node_t) :: copy(-1:n - 2)
        integer, allocatable :: a(:)
        integer :: i

        copy = nodes
        a = next(nodes%id)
        if (lbound(a, 1) /= 1 .or. size(a) /= n) error stop 1
        if (any(a /= [(7*i + 1, i = 1, n)])) error stop 2
        deallocate(a)
        a = next(next(copy%id))*2
        if (lbound(a, 1) /= 1 .or. size(a) /= n) error stop 3
        if (any(a /= [(14*i + 4, i = 1, n)])) error stop 4
        deallocate(a)
        allocate(a(-5:1), source=0) ! of another shape
        a = next(nodes%links(2))
        if (lbound(a, 1) /= 1 .or. size(a) /= n) error stop 5
        if (any(a /= [(1 - i, i = 1, n)])) error stop 6
        a = next(nodes(2:n)%id)
        if (size(a) /= n - 1) error stop 7
        if (any(a /= [(7*i + 1, i = 2, n)])) error stop 8
    end subroutine
end module

program elemental_struct_component_02
    use elemental_struct_component_02_mod
    implicit none
    type(node_t) :: nodes(3)
    integer :: i
    do i = 1, 3
        nodes(i)%id = 7*i
        nodes(i)%links = [i, -i]
    end do
    call check(3, nodes)
    print *, "ok"
end program
