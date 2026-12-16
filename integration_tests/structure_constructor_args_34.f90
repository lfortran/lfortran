! Omitting a nonallocatable derived-type component whose own type has
! allocatable components (directly or recursively) in a structure constructor
! leaves those allocatable components unallocated and deallocates any prior
! allocation on assignment (#13304).
module structure_constructor_args_34_m
    implicit none

    type :: inner_t
        integer, allocatable :: ia(:)
    end type inner_t

    type :: outer_t
        type(inner_t) :: c
        integer :: x = 1
    end type outer_t

    type :: wrapper_t
        type(outer_t) :: o = outer_t(x=42)
    end type wrapper_t
end module structure_constructor_args_34_m

program structure_constructor_args_34
    use structure_constructor_args_34_m, only: outer_t, wrapper_t
    implicit none

    type :: leaf_t
        integer, allocatable :: ia(:)
    end type leaf_t

    type :: mid_t
        type(leaf_t) :: l
    end type mid_t

    type :: deep_outer_t
        type(mid_t) :: m
        integer :: k = 10
    end type deep_outer_t

    type :: mixed_inner_t
        integer, allocatable :: ia(:)
        integer :: undef_val
        integer :: def_val = 7
    end type mixed_inner_t

    type :: mixed_outer_t
        type(mixed_inner_t) :: c
    end type mixed_outer_t

    type :: scalar_alloc_inner_t
        integer, allocatable :: s
    end type scalar_alloc_inner_t

    type :: scalar_alloc_outer_t
        type(scalar_alloc_inner_t) :: c
    end type scalar_alloc_outer_t

    type :: arr_outer_t
        type(leaf_t) :: c(2)
    end type arr_outer_t

    type :: base_alloc_t
        integer, allocatable :: ia(:)
    end type base_alloc_t

    type, extends(base_alloc_t) :: child_alloc_t
        integer :: tag = 3
    end type child_alloc_t

    type :: ext_outer_t
        type(child_alloc_t) :: c
    end type ext_outer_t

    type(outer_t), parameter :: p_outer = outer_t(x=9)
    type(outer_t) :: o
    type(wrapper_t) :: w
    type(deep_outer_t) :: d
    type(mixed_outer_t) :: mx
    type(scalar_alloc_outer_t) :: so
    type(arr_outer_t) :: ao
    type(ext_outer_t) :: eo

    ! 1. Executable structure constructor must deallocate prior allocation
    allocate(o%c%ia(3))
    o%c%ia = [1, 2, 3]
    o = outer_t(x=5)
    if (o%x /= 5) error stop 1
    if (allocated(o%c%ia)) error stop 2

    allocate(o%c%ia(2))
    o = outer_t()
    if (o%x /= 1) error stop 3
    if (allocated(o%c%ia)) error stop 4

    ! 2. Component default initializer (module wrapper_t without importing inner_t)
    if (w%o%x /= 42) error stop 5
    if (allocated(w%o%c%ia)) error stop 6

    ! 3. Parameter initializer
    if (p_outer%x /= 9) error stop 7
    allocate(o%c%ia(2))
    o = p_outer
    if (o%x /= 9) error stop 8
    if (allocated(o%c%ia)) error stop 20

    ! 4. Recursive nested derived types (outer -> mid -> leaf)
    allocate(d%m%l%ia(4))
    d%m%l%ia = [10, 20, 30, 40]
    d = deep_outer_t()
    if (d%k /= 10) error stop 9
    if (allocated(d%m%l%ia)) error stop 10

    ! 5. Mixed allocatable + default-initialized + uninitialized components
    allocate(mx%c%ia(2))
    mx = mixed_outer_t()
    if (mx%c%def_val /= 7) error stop 11
    if (allocated(mx%c%ia)) error stop 12

    ! 6. Allocatable scalar component in inner type
    allocate(so%c%s)
    so%c%s = 99
    so = scalar_alloc_outer_t()
    if (allocated(so%c%s)) error stop 13

    ! 7. Array component of allocatable-only inner type
    allocate(ao%c(1)%ia(2))
    allocate(ao%c(2)%ia(3))
    ao = arr_outer_t()
    if (allocated(ao%c(1)%ia)) error stop 14
    if (allocated(ao%c(2)%ia)) error stop 15

    ! 8. Extended derived type whose parent has an allocatable component
    allocate(eo%c%ia(2))
    eo = ext_outer_t()
    if (eo%c%tag /= 3) error stop 16
    if (allocated(eo%c%ia)) error stop 17

    ! 9. Passing structure constructor directly to a procedure
    call check_outer(outer_t(x=7), 7)

    print *, "ok"

contains

    subroutine check_outer(val, expected_x)
        type(outer_t), intent(in) :: val
        integer, intent(in) :: expected_x
        if (val%x /= expected_x) error stop 18
        if (allocated(val%c%ia)) error stop 19
    end subroutine check_outer

end program structure_constructor_args_34
