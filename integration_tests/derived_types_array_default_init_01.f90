module derived_types_array_default_init_01_mod
    implicit none
    type :: axis_t
        integer :: n = 7
    end type
    type :: patch_t
        integer :: id = 0
        type(axis_t) :: axes(3) = axis_t()
    end type
end module

program derived_types_array_default_init_01
    use derived_types_array_default_init_01_mod, only: axis_t, patch_t
    implicit none
    type(patch_t) :: p
    p = patch_t(id=5)
    if (p%id /= 5) error stop 1
    if (any(p%axes%n /= [7, 7, 7])) error stop 2
    print *, "ok"
end program
