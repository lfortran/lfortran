program c_ptr_array_c_02
    use iso_c_binding, only: c_ptr, c_null_ptr, c_loc, c_associated
    implicit none

    integer, target :: x, y
    type(c_ptr) :: p1, p2
    type(c_ptr), allocatable :: cp_alloc, cp_alloc2

    x = 10
    y = 20
    p1 = c_loc(x)
    p2 = c_loc(y)

    allocate(cp_alloc, cp_alloc2)
    cp_alloc = c_null_ptr
    if (c_associated(cp_alloc)) error stop 1
    if (c_associated(cp_alloc, c_null_ptr)) error stop 2

    cp_alloc = c_loc(x)
    cp_alloc2 = c_loc(x)
    if (.not. c_associated(cp_alloc)) error stop 3
    if (.not. c_associated(cp_alloc, c_loc(x))) error stop 4
    if (.not. c_associated(cp_alloc, p1)) error stop 5
    if (.not. c_associated(p1, cp_alloc)) error stop 6
    if (.not. c_associated(cp_alloc, cp_alloc2)) error stop 7
    if (c_associated(cp_alloc, p2)) error stop 8
    if (c_associated(p2, cp_alloc)) error stop 9

    deallocate(cp_alloc, cp_alloc2)
    print *, "ok"
end program c_ptr_array_c_02
