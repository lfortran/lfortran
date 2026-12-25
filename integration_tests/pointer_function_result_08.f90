! `p => f(p)`, where the argument is the pointer that is assigned: the
! function reads its argument after it has allocated the result, and
! deallocates it. The new target stays allocated when the procedure with
! the pointer assignment returns.
module pointer_function_result_08_m
    implicit none

    type :: node
        integer :: id = 0
        type(node), pointer :: below => null()
    end type

    type, extends(node) :: colored_node
        integer :: color = 3
    end type

    type :: store
        type(node), pointer :: list(:) => null()
        type(node), pointer :: top => null()
        class(node), pointer :: any_list(:) => null()
        class(node), pointer :: any_node => null()
        integer, pointer :: counts(:) => null()
    contains
        procedure :: resized
    end type

    type(node), pointer :: shared(:) => null()
contains
    function longer(from, length) result(to)
        type(node), pointer :: from(:), to(:)
        integer, intent(in) :: length
        integer :: j
        allocate(to(length))
        do j = 1, size(from)
            to(j)%id = from(lbound(from, 1) + j - 1)%id
        end do
        deallocate(from)
    end function

    function longer_counts(from, length) result(to)
        integer, pointer :: from(:), to(:)
        integer, intent(in) :: length
        allocate(to(length))
        to = -1
        to(:size(from)) = from
        deallocate(from)
    end function

    function longer_class(from, length) result(to)
        class(node), pointer :: from(:), to(:)
        integer, intent(in) :: length
        integer :: j
        allocate(colored_node :: to(length))
        do j = 1, size(from)
            to(j)%id = from(j)%id
        end do
        deallocate(from)
    end function

    function pushed(onto, id) result(new_top)
        type(node), pointer :: onto, new_top
        integer, intent(in) :: id
        allocate(new_top)
        new_top%id = id
        new_top%below => onto
    end function

    function successor(of) result(next)
        class(node), pointer :: of, next
        allocate(colored_node :: next)
        next%id = of%id + 1
        deallocate(of)
    end function

    function resized(self, length) result(to)
        class(store), intent(inout) :: self
        integer, intent(in) :: length
        type(node), pointer :: to(:)
        integer :: j
        allocate(to(length))
        do j = 1, min(length, size(self%list))
            to(j)%id = self%list(j)%id
        end do
        deallocate(self%list)
    end function

    subroutine grow_dummy(p)
        type(node), pointer :: p(:)
        p => longer(p, size(p) + 1)
    end subroutine

    subroutine grow_shared()
        shared => longer(shared, 6)
    end subroutine

    subroutine grow_components(s)
        type(store), intent(inout) :: s
        s%list => longer(s%list, 7)
        s%top => pushed(s%top, 11)
        s%top => pushed(s%top, 12)
        s%any_list => longer_class(s%any_list, 4)
        s%any_node => successor(s%any_node)
        s%counts => longer_counts(s%counts, 4)
    end subroutine

    subroutine grow_type_bound(s)
        type(store), intent(inout) :: s
        s%list => s%resized(9)
    end subroutine

    subroutine shrink_with_bounds(s)
        type(store), intent(inout) :: s
        s%list(0:) => s%resized(3)
        s%list(-1:) => longer(s%list, 8)
    end subroutine
end module

program pointer_function_result_08
    use pointer_function_result_08_m
    implicit none
    type(node), pointer :: p(:), other(:)
    type(store) :: s
    integer :: j

    allocate(p(2))
    p(1)%id = 7
    p(2)%id = 8
    do j = 1, 3
        call grow_dummy(p)
    end do
    if (size(p) /= 5) error stop 1
    if (p(1)%id /= 7 .or. p(2)%id /= 8 .or. p(5)%id /= 0) error stop 2

    ! The argument is another pointer
    other => longer(p, 6)
    if (size(other) /= 6) error stop 3
    if (other(1)%id /= 7 .or. other(2)%id /= 8) error stop 4
    deallocate(other)

    allocate(shared(2))
    shared(1)%id = 5
    shared(2)%id = 6
    call grow_shared()
    if (size(shared) /= 6) error stop 5
    if (shared(1)%id /= 5 .or. shared(2)%id /= 6) error stop 6
    deallocate(shared)

    allocate(s%list(2), s%counts(2))
    s%list(1)%id = 1
    s%list(2)%id = 2
    s%counts = [21, 22]
    allocate(colored_node :: s%any_list(2))
    s%any_list(1)%id = 31
    s%any_list(2)%id = 32
    allocate(colored_node :: s%any_node)
    s%any_node%id = 41
    call grow_components(s)
    if (size(s%list) /= 7) error stop 7
    if (s%list(1)%id /= 1 .or. s%list(2)%id /= 2) error stop 8
    if (s%top%id /= 12 .or. s%top%below%id /= 11) error stop 9
    if (associated(s%top%below%below)) error stop 10
    if (any(s%counts /= [21, 22, -1, -1])) error stop 11
    if (size(s%any_list) /= 4) error stop 12
    if (s%any_list(1)%id /= 31 .or. s%any_list(2)%id /= 32) error stop 13
    select type (list => s%any_list)
    type is (colored_node)
        if (list(4)%color /= 3) error stop 14
    class default
        error stop 15
    end select
    if (s%any_node%id /= 42) error stop 16

    call grow_type_bound(s)
    if (size(s%list) /= 9) error stop 17
    if (s%list(1)%id /= 1 .or. s%list(2)%id /= 2) error stop 18
    call shrink_with_bounds(s)
    if (lbound(s%list, 1) /= -1 .or. ubound(s%list, 1) /= 6) error stop 19
    if (s%list(-1)%id /= 1 .or. s%list(0)%id /= 2) error stop 20

    deallocate(s%top%below)
    deallocate(s%top)
    deallocate(s%list, s%counts, s%any_list, s%any_node)
    print *, "ok"
end program
