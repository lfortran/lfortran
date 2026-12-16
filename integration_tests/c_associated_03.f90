module c_associated_03_mod
    implicit none
contains
    subroutine cb() bind(c)
    end subroutine
end module

program c_associated_03
    ! c_null_ptr and c_null_funptr are valid C_PTR_2 arguments of
    ! c_associated, and its arguments can be passed by the keywords
    ! C_PTR_1 and C_PTR_2
    use iso_c_binding, only: c_ptr, c_funptr, c_null_ptr, c_null_funptr, &
        c_associated, c_loc, c_funloc
    use c_associated_03_mod, only: cb
    implicit none
    real, target :: x, y
    type(c_ptr) :: p, q
    type(c_funptr) :: fp
    type(c_ptr), parameter :: my_null = c_null_ptr
    type(c_funptr), parameter :: my_fnull = c_null_funptr

    p = c_loc(x)
    q = c_loc(y)
    fp = c_funloc(cb)

    if (c_associated(p, c_null_ptr)) error stop 1
    if (c_associated(c_loc(x), c_null_ptr)) error stop 2
    if (c_associated(fp, c_null_funptr)) error stop 3
    if (c_associated(c_null_ptr, p)) error stop 4
    if (c_associated(c_null_funptr, fp)) error stop 5
    if (c_associated(c_null_ptr, c_null_ptr)) error stop 12
    if (c_associated(c_null_funptr, c_null_funptr)) error stop 13
    if (c_associated(p, my_null)) error stop 14
    if (c_associated(my_null, p)) error stop 15
    if (c_associated(fp, my_fnull)) error stop 16
    if (c_associated(my_fnull, fp)) error stop 17

    if (c_associated(c_ptr_1=p, c_ptr_2=c_null_ptr)) error stop 6
    if (.not. c_associated(c_ptr_1=p, c_ptr_2=c_loc(x))) error stop 7
    if (c_associated(c_ptr_2=q, c_ptr_1=p)) error stop 8
    if (.not. c_associated(p, c_ptr_2=p)) error stop 9
    if (.not. c_associated(c_ptr_1=p)) error stop 10
    if (.not. c_associated(c_ptr_1=fp, c_ptr_2=c_funloc(cb))) error stop 11

    print *, "ok"
end program
