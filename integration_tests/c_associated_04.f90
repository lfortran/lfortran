module c_associated_04_mod
    use iso_c_binding, only: c_ptr, c_null_ptr, c_associated
    implicit none
contains
    subroutine cb() bind(c)
    end subroutine

    function get_null() result(r)
        type(c_ptr) :: r
        r = c_null_ptr
    end function

    logical function same_by_value(a, b) result(r)
        type(c_ptr), value :: a, b
        r = c_associated(a, b)
    end function

    logical function same_by_reference(a, b) result(r)
        type(c_ptr), intent(in) :: a, b
        r = c_associated(a, b)
    end function
end module

program c_associated_04
    ! c_associated(c_ptr_1, c_ptr_2) is false whenever c_ptr_1 is a C null
    ! pointer, even if c_ptr_2 is a C null pointer as well
    use iso_c_binding, only: c_ptr, c_funptr, c_null_ptr, c_null_funptr, &
        c_associated, c_loc, c_funloc
    use c_associated_04_mod, only: cb, get_null, same_by_value, &
        same_by_reference
    implicit none
    type :: ptr_holder
        type(c_ptr) :: ptr
    end type
    real, target :: x, y
    type(c_ptr) :: z, w, p, q, arr(2)
    type(c_funptr) :: fz, fw, fp
    type(c_ptr), parameter :: my_null = c_null_ptr
    type(c_funptr), parameter :: my_fnull = c_null_funptr
    type(ptr_holder) :: h1, h2

    z = c_null_ptr
    w = c_null_ptr
    fz = c_null_funptr
    fw = c_null_funptr
    p = c_loc(x)
    q = c_loc(y)
    fp = c_funloc(cb)
    arr(1) = c_null_ptr
    arr(2) = c_null_ptr
    h1%ptr = c_null_ptr
    h2%ptr = c_null_ptr

    if (c_associated(z, w)) error stop 1
    if (c_associated(z, z)) error stop 2
    if (c_associated(fz, fw)) error stop 3
    if (c_associated(fz, fz)) error stop 4
    if (c_associated(z, c_null_ptr)) error stop 5
    if (c_associated(fz, c_null_funptr)) error stop 6
    if (c_associated(arr(1), arr(2))) error stop 7
    if (c_associated(get_null(), z)) error stop 8
    if (c_associated(z, get_null())) error stop 9
    if (same_by_value(z, w)) error stop 10
    if (same_by_reference(z, w)) error stop 11
    if (c_associated(c_null_ptr, c_null_ptr)) error stop 23
    if (c_associated(c_null_funptr, c_null_funptr)) error stop 24
    if (c_associated(z, my_null)) error stop 25
    if (c_associated(my_null, z)) error stop 26
    if (c_associated(my_null, my_null)) error stop 27
    if (c_associated(fz, my_fnull)) error stop 28
    if (c_associated(my_fnull, fz)) error stop 29
    if (c_associated(my_fnull, my_fnull)) error stop 30
    if (c_associated(h1%ptr, h2%ptr)) error stop 31

    if (c_associated(z, p)) error stop 12
    if (c_associated(p, z)) error stop 13
    if (c_associated(fz, fp)) error stop 14
    if (c_associated(fp, fz)) error stop 15
    if (c_associated(p, my_null)) error stop 32
    if (c_associated(fp, my_fnull)) error stop 33
    if (.not. c_associated(p, p)) error stop 16
    if (.not. c_associated(p, c_loc(x))) error stop 17
    if (c_associated(p, q)) error stop 18
    if (.not. c_associated(fp, c_funloc(cb))) error stop 19
    if (.not. same_by_value(p, p)) error stop 20
    if (same_by_value(p, q)) error stop 21
    if (.not. same_by_reference(p, p)) error stop 22

    arr(1) = p
    arr(2) = p
    h1%ptr = p
    h2%ptr = p
    if (.not. c_associated(arr(1), arr(2))) error stop 34
    if (.not. c_associated(p, arr(2))) error stop 35
    if (c_associated(arr(1), q)) error stop 36
    if (.not. c_associated(h1%ptr, h2%ptr)) error stop 37
    if (.not. c_associated(p, h2%ptr)) error stop 38
    if (c_associated(q, h2%ptr)) error stop 39

    print *, "ok"
end program
