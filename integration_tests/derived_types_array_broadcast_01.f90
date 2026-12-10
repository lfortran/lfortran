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

    type(outer_t), save :: g_var
end module derived_types_array_broadcast_01_m

program derived_types_array_broadcast_01
    use derived_types_array_broadcast_01_m
    implicit none
    integer :: i, j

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
end program derived_types_array_broadcast_01
