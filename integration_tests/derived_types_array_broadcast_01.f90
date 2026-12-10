module derived_types_array_broadcast_01_m
    implicit none

    type req_t
        integer :: handle
    end type req_t

    type inner_t
        type(req_t) :: reqs(2) = req_t(-1)
        type(req_t) :: reqs2d(2, 3) = req_t(-2)
        integer :: vals(300) = 7
    end type inner_t

    type outer_t
        type(inner_t) :: x = inner_t()
        type(inner_t) :: xs(2) = inner_t()
    end type outer_t

    type mutable_elem_t
        character(len=4) :: name = 'abcd'
        character(len=4) :: names(2) = ['abcd', 'efgh']
        integer, pointer :: p(:) => null()
    end type mutable_elem_t

    type mutable_outer_t
        type(mutable_elem_t) :: xs(2) = mutable_elem_t()
    end type mutable_outer_t

    type(outer_t), save :: g_var
    type(mutable_outer_t), save :: g_mut = mutable_outer_t()
end module derived_types_array_broadcast_01_m

program derived_types_array_broadcast_01
    use derived_types_array_broadcast_01_m
    implicit none
    integer :: i, j
    integer, target :: a(3) = [1, 2, 3]

    if (g_var%x%reqs(1)%handle /= -1) error stop 1
    if (g_var%x%reqs(2)%handle /= -1) error stop 2

    do j = 1, 3
        do i = 1, 2
            if (g_var%x%reqs2d(i, j)%handle /= -2) error stop 3
        end do
    end do

    if (any(g_var%x%vals /= 7)) error stop 4

    do i = 1, 2
        if (g_var%xs(i)%reqs(1)%handle /= -1) error stop 5
        if (g_var%xs(i)%reqs(2)%handle /= -1) error stop 6
        if (g_var%xs(i)%reqs2d(2, 3)%handle /= -2) error stop 7
        if (g_var%xs(i)%vals(1) /= 7 .or. g_var%xs(i)%vals(300) /= 7) error stop 8
    end do

    ! Mutating one broadcast element must not alias other elements.
    g_mut%xs(1)%name = 'wxyz'
    if (g_mut%xs(1)%name /= 'wxyz') error stop 9
    if (g_mut%xs(2)%name /= 'abcd') error stop 10

    g_mut%xs(1)%names(1) = 'wxyz'
    if (g_mut%xs(1)%names(1) /= 'wxyz') error stop 11
    if (g_mut%xs(1)%names(2) /= 'efgh') error stop 12
    if (g_mut%xs(2)%names(1) /= 'abcd') error stop 13
    if (g_mut%xs(2)%names(2) /= 'efgh') error stop 14

    if (associated(g_mut%xs(1)%p)) error stop 15
    if (associated(g_mut%xs(2)%p)) error stop 16
    g_mut%xs(1)%p => a
    if (.not. associated(g_mut%xs(1)%p)) error stop 17
    if (any(g_mut%xs(1)%p /= [1, 2, 3])) error stop 18
    if (associated(g_mut%xs(2)%p)) error stop 19
end program derived_types_array_broadcast_01
