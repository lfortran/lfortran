module c_ptr_array_c_01_mod
    use iso_c_binding, only: c_ptr, c_null_ptr, c_funptr, c_null_funptr, &
        c_associated
    implicit none

    type(c_ptr), parameter :: mod_ptrs(2) = [c_null_ptr, c_null_ptr]
    type(c_funptr), parameter :: mod_fptrs(2) = [c_null_funptr, c_null_funptr]
    type(c_ptr) :: mod_arr(2)

    type :: cptr_holder_t
        type(c_ptr) :: pa(2) = [c_null_ptr, c_null_ptr]
        type(c_funptr) :: fpa(2) = [c_null_funptr, c_null_funptr]
    end type cptr_holder_t

contains

    subroutine check_all_null(p)
        type(c_ptr), intent(in) :: p(:)
        integer :: i
        if (size(p) /= 2) error stop 101
        do i = 1, size(p)
            if (c_associated(p(i))) error stop 102
        end do
    end subroutine check_all_null

    subroutine check_cptr_arr(p, expected_first)
        type(c_ptr), intent(in) :: p(:)
        type(c_ptr), intent(in) :: expected_first
        if (size(p) /= 3) error stop 103
        if (.not. c_associated(p(1))) error stop 104
        if (.not. c_associated(p(1), expected_first)) error stop 105
        if (c_associated(p(2))) error stop 106
        if (.not. c_associated(p(3))) error stop 107
    end subroutine check_cptr_arr

    subroutine check_cfunptr_arr(fp)
        type(c_funptr), intent(in) :: fp(:)
        integer :: i
        if (size(fp) /= 2) error stop 108
        do i = 1, size(fp)
            if (c_associated(fp(i))) error stop 109
        end do
    end subroutine check_cfunptr_arr

end module c_ptr_array_c_01_mod

program c_ptr_array_c_01
    use iso_c_binding, only: c_ptr, c_null_ptr, c_funptr, c_null_funptr, &
        c_loc, c_associated
    use c_ptr_array_c_01_mod, only: mod_ptrs, mod_fptrs, mod_arr, &
        cptr_holder_t, check_all_null, check_cptr_arr, check_cfunptr_arr
    implicit none

    type(c_ptr), parameter :: ptrs(2) = [c_null_ptr, c_null_ptr]
    type(c_funptr), parameter :: fptrs(2) = [c_null_funptr, c_null_funptr]
    integer, target :: x, y
    type(c_ptr) :: arr(3)
    type(c_funptr) :: farr(2)
    type(c_ptr), allocatable :: alloc_p(:)
    type(c_funptr), allocatable :: alloc_fp(:)
    type(c_ptr), target :: tgt(2)
    type(c_ptr), pointer :: pp(:)
    type(cptr_holder_t) :: h
    integer :: i

    x = 42
    y = 99

    ! 1. Local and module parameter arrays of c_ptr and c_funptr
    do i = 1, 2
        if (c_associated(ptrs(i))) error stop 1
        if (c_associated(fptrs(i))) error stop 2
        if (c_associated(mod_ptrs(i))) error stop 3
        if (c_associated(mod_fptrs(i))) error stop 4
    end do
    call check_all_null(ptrs)
    call check_all_null(mod_ptrs)
    call check_cfunptr_arr(fptrs)
    call check_cfunptr_arr(mod_fptrs)

    ! 2. Mutable local and module arrays
    arr(1) = c_loc(x)
    arr(2) = c_null_ptr
    arr(3) = c_loc(y)
    call check_cptr_arr(arr, c_loc(x))
    if (c_associated(arr(1), arr(3))) error stop 5

    mod_arr(1) = c_loc(x)
    mod_arr(2) = c_null_ptr
    if (.not. c_associated(mod_arr(1), c_loc(x))) error stop 6
    if (c_associated(mod_arr(2))) error stop 7

    farr(1) = c_null_funptr
    farr(2) = c_null_funptr
    call check_cfunptr_arr(farr)

    ! 3. Allocatable arrays of c_ptr and c_funptr
    allocate(alloc_p(3))
    alloc_p(1) = c_loc(x)
    alloc_p(2) = c_null_ptr
    alloc_p(3) = c_loc(y)
    call check_cptr_arr(alloc_p, c_loc(x))
    deallocate(alloc_p)

    allocate(alloc_fp(2))
    alloc_fp(1) = c_null_funptr
    alloc_fp(2) = c_null_funptr
    call check_cfunptr_arr(alloc_fp)
    deallocate(alloc_fp)

    ! 4. Pointer array of c_ptr
    tgt(1) = c_loc(x)
    tgt(2) = c_null_ptr
    pp => tgt
    if (.not. associated(pp)) error stop 8
    if (.not. c_associated(pp(1), c_loc(x))) error stop 9
    if (c_associated(pp(2))) error stop 10
    pp => null()
    if (associated(pp)) error stop 11

    ! 5. Derived-type component arrays of c_ptr and c_funptr
    do i = 1, 2
        if (c_associated(h%pa(i))) error stop 12
        if (c_associated(h%fpa(i))) error stop 13
    end do
    h%pa(1) = c_loc(x)
    if (.not. c_associated(h%pa(1), c_loc(x))) error stop 14
    if (c_associated(h%pa(2))) error stop 15

    ! 6. ArrayConstant expressions passed directly
    call check_all_null([c_null_ptr, c_null_ptr])
    call check_cfunptr_arr([c_null_funptr, c_null_funptr])

    print *, "ok"
end program c_ptr_array_c_01
