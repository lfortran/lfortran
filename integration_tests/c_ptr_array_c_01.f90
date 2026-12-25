module c_ptr_array_c_01_mod
    use iso_c_binding, only: c_ptr, c_null_ptr, c_funptr, c_null_funptr, &
        c_associated
    implicit none

    type(c_ptr), parameter :: mod_ptrs(2) = [c_null_ptr, c_null_ptr]
    type(c_funptr), parameter :: mod_fptrs(2) = [c_null_funptr, c_null_funptr]
    type(c_ptr) :: mod_arr(2)

    type :: cptr_holder_t
        type(c_ptr) :: pa(2) = [c_null_ptr, c_null_ptr]
        type(c_ptr) :: neg_pa(-1:1) = [c_null_ptr, c_null_ptr, c_null_ptr]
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

    subroutine set_cptr(p, src)
        type(c_ptr), intent(out) :: p
        type(c_ptr), intent(in) :: src
        p = src
    end subroutine set_cptr

    subroutine swap_cptr(a, b)
        type(c_ptr), intent(inout) :: a, b
        type(c_ptr) :: tmp
        tmp = a
        a = b
        b = tmp
    end subroutine swap_cptr

    subroutine check_inout_null(p)
        type(c_ptr), intent(inout) :: p
        if (c_associated(p)) error stop 110
    end subroutine check_inout_null

    subroutine check_cptr_in(p, expected)
        type(c_ptr), intent(in) :: p
        type(c_ptr), intent(in) :: expected
        if (.not. c_associated(p, expected)) error stop 111
    end subroutine check_cptr_in

    subroutine check_cptr_value(p, expected)
        type(c_ptr), value :: p
        type(c_ptr), intent(in) :: expected
        if (.not. c_associated(p, expected)) error stop 112
        p = c_null_ptr
        if (c_associated(p)) error stop 113
    end subroutine check_cptr_value

    subroutine reset_cfunptr(fp)
        type(c_funptr), intent(out) :: fp
        fp = c_null_funptr
    end subroutine reset_cfunptr

    subroutine check_cfunptr_inout_null(fp)
        type(c_funptr), intent(inout) :: fp
        if (c_associated(fp)) error stop 114
    end subroutine check_cfunptr_inout_null

end module c_ptr_array_c_01_mod

program c_ptr_array_c_01
    use iso_c_binding, only: c_ptr, c_null_ptr, c_funptr, c_null_funptr, &
        c_loc, c_associated
    use c_ptr_array_c_01_mod, only: mod_ptrs, mod_fptrs, mod_arr, &
        cptr_holder_t, check_all_null, check_cptr_arr, check_cfunptr_arr, &
        set_cptr, swap_cptr, check_inout_null, check_cptr_in, &
        check_cptr_value, reset_cfunptr, check_cfunptr_inout_null
    implicit none

    type(c_ptr), parameter :: ptrs(2) = [c_null_ptr, c_null_ptr]
    type(c_funptr), parameter :: fptrs(2) = [c_null_funptr, c_null_funptr]
    integer, target :: x, y
    integer, pointer :: ip
    type(c_ptr) :: arr(3), neg_arr(-1:1)
    type(c_ptr) :: p1, p2
    type(c_ptr), target :: ct1, ct2
    type(c_ptr), pointer :: cp_ptr
    type(c_ptr), allocatable :: cp_alloc
    type(c_funptr) :: farr(2), fp1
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

    ! 5. Derived-type component arrays (including negative lower bounds)
    do i = 1, 2
        if (c_associated(h%pa(i))) error stop 12
        if (c_associated(h%fpa(i))) error stop 13
    end do
    h%pa(1) = c_loc(x)
    if (.not. c_associated(h%pa(1), c_loc(x))) error stop 14
    if (c_associated(h%pa(2))) error stop 15

    do i = -1, 1
        if (c_associated(h%neg_pa(i))) error stop 16
    end do
    h%neg_pa(-1) = c_loc(x)
    h%neg_pa(0) = c_null_ptr
    h%neg_pa(1) = c_loc(y)
    if (.not. c_associated(h%neg_pa(-1), c_loc(x))) error stop 17
    if (c_associated(h%neg_pa(0))) error stop 18
    if (.not. c_associated(h%neg_pa(1), c_loc(y))) error stop 19

    neg_arr(-1) = c_loc(x)
    neg_arr(0) = c_null_ptr
    neg_arr(1) = c_loc(y)
    if (.not. c_associated(neg_arr(-1), c_loc(x))) error stop 20
    if (c_associated(neg_arr(0))) error stop 21
    if (.not. c_associated(neg_arr(1), c_loc(y))) error stop 22

    ! 6. ArrayConstant expressions passed directly
    call check_all_null([c_null_ptr, c_null_ptr])
    call check_cfunptr_arr([c_null_funptr, c_null_funptr])

    ! 7. Scalar c_ptr / c_funptr dummies (intent(in), intent(out), intent(inout), value)
    call set_cptr(p1, c_loc(x))
    call set_cptr(p2, c_loc(y))
    call check_cptr_in(p1, c_loc(x))
    call check_cptr_value(p1, c_loc(x))
    if (.not. c_associated(p1, c_loc(x))) error stop 23
    call swap_cptr(p1, p2)
    if (.not. c_associated(p1, c_loc(y))) error stop 24
    if (.not. c_associated(p2, c_loc(x))) error stop 25

    ! Array elements passed to scalar c_ptr dummies
    call check_cptr_in(arr(1), c_loc(x))
    call check_cptr_value(arr(1), c_loc(x))
    if (.not. c_associated(arr(1), c_loc(x))) error stop 26
    call check_inout_null(arr(2))
    call swap_cptr(arr(1), arr(3))
    if (.not. c_associated(arr(1), c_loc(y))) error stop 27
    if (.not. c_associated(arr(3), c_loc(x))) error stop 28
    call set_cptr(arr(2), c_loc(x))
    if (.not. c_associated(arr(2), c_loc(x))) error stop 29
    call set_cptr(neg_arr(0), c_loc(y))
    if (.not. c_associated(neg_arr(0), c_loc(y))) error stop 30
    call set_cptr(h%neg_pa(0), c_loc(x))
    if (.not. c_associated(h%neg_pa(0), c_loc(x))) error stop 31

    call reset_cfunptr(fp1)
    call check_cfunptr_inout_null(fp1)
    call reset_cfunptr(farr(1))
    call check_cfunptr_inout_null(farr(1))

    ! 8. Scalar allocatable c_ptr in 1-arg and 2-arg c_associated
    allocate(cp_alloc)
    cp_alloc = c_null_ptr
    if (c_associated(cp_alloc)) error stop 32
    cp_alloc = c_loc(x)
    p2 = c_loc(y)
    if (.not. c_associated(cp_alloc)) error stop 33
    if (.not. c_associated(cp_alloc, c_loc(x))) error stop 34
    if (c_associated(cp_alloc, p2)) error stop 35
    deallocate(cp_alloc)

    ! 9. Fortran pointer associated(p, target) for integer and type(c_ptr)
    ip => x
    if (.not. associated(ip)) error stop 36
    if (.not. associated(ip, x)) error stop 37
    if (associated(ip, y)) error stop 38

    ct1 = c_loc(x)
    ct2 = c_loc(y)
    cp_ptr => ct1
    if (.not. associated(cp_ptr)) error stop 39
    if (.not. associated(cp_ptr, ct1)) error stop 40
    if (associated(cp_ptr, ct2)) error stop 41

    print *, "ok"
end program c_ptr_array_c_01
