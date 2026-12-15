module finalization_68_mod
    implicit none
    integer :: box_final_calls = 0
    integer :: peer_final_calls = 0
    integer :: node_final_calls = 0

    type :: box_t
        integer :: val = 0
        integer, allocatable :: arr(:)
    contains
        final :: box_final
    end type

    type :: outer_t
        type(box_t) :: inner
    end type

    type :: holder_t
        integer :: tag = 0
        type(box_t), allocatable :: child
    end type

    type :: peer_t
        integer :: val = 0
        type(peer_t), pointer :: peer => null()
    contains
        final :: peer_final
    end type

    type :: node_t
        integer :: val = 0
        type(node_t), allocatable :: child
    contains
        final :: node_final
    end type

contains

    subroutine box_final(self)
        type(box_t), intent(inout) :: self
        box_final_calls = box_final_calls + 1
        self%val = -999
        if (allocated(self%arr)) self%arr = -1
    end subroutine

    subroutine peer_final(self)
        type(peer_t), intent(inout) :: self
        peer_final_calls = peer_final_calls + 1
        if (associated(self%peer)) self%peer%val = -777
    end subroutine

    subroutine node_final(self)
        type(node_t), intent(inout) :: self
        node_final_calls = node_final_calls + 1
        self%val = -888
    end subroutine

end module

program finalization_68
    use finalization_68_mod
    implicit none

    call test_self_assign()
    call test_nested_component_self_assign()
    call test_allocatable_component_self_assign()
    call test_peer_mutating_final()
    call test_aliased_child_assign()

contains

    subroutine test_self_assign()
        type(box_t) :: a
        box_final_calls = 0
        a%val = 42
        allocate(a%arr(3))
        a%arr = [10, 20, 30]

        a = a

        if (box_final_calls /= 1) error stop 1
        if (a%val /= 42) error stop 2
        if (.not. allocated(a%arr)) error stop 3
        if (size(a%arr) /= 3) error stop 4
        if (any(a%arr /= [10, 20, 30])) error stop 5
    end subroutine

    subroutine test_nested_component_self_assign()
        type(outer_t) :: o
        box_final_calls = 0
        o%inner%val = 77
        allocate(o%inner%arr(2))
        o%inner%arr = [7, 8]

        o = o

        if (box_final_calls /= 1) error stop 6
        if (o%inner%val /= 77) error stop 7
        if (.not. allocated(o%inner%arr)) error stop 8
        if (any(o%inner%arr /= [7, 8])) error stop 9
    end subroutine

    subroutine test_allocatable_component_self_assign()
        type(holder_t) :: h
        box_final_calls = 0
        h%tag = 5
        allocate(h%child)
        h%child%val = 99
        allocate(h%child%arr(2))
        h%child%arr = [11, 22]

        h = h

        if (box_final_calls /= 1) error stop 10
        if (h%tag /= 5) error stop 11
        if (.not. allocated(h%child)) error stop 12
        if (h%child%val /= 99) error stop 13
        if (.not. allocated(h%child%arr)) error stop 14
        if (any(h%child%arr /= [11, 22])) error stop 15
    end subroutine

    subroutine test_peer_mutating_final()
        type(peer_t), target :: a, b
        peer_final_calls = 0
        a%val = 1
        b%val = 42
        a%peer => b

        a = b

        if (peer_final_calls /= 1) error stop 16
        if (a%val /= 42) error stop 17
        if (b%val /= -777) error stop 18
    end subroutine

    subroutine test_aliased_child_assign()
        type(node_t) :: root
        node_final_calls = 0
        root%val = 1
        allocate(root%child)
        root%child%val = 2

        root = root%child

        if (node_final_calls /= 2) error stop 19
        if (root%val /= 2) error stop 20
        if (allocated(root%child)) error stop 21
    end subroutine

end program
