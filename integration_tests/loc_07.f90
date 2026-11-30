program loc_07
    use iso_c_binding, only: c_loc, c_ptr, c_associated, c_f_pointer, c_int
    implicit none
    integer, target :: b(4)
    integer(c_int), pointer :: q(:)
    character(3), target :: a(4)
    type(c_ptr) :: cp

    ! c_loc of a contiguous section is the address of its first element
    b = [10, 20, 30, 40]
    cp = c_loc(b(2:3))
    if (.not. c_associated(cp, c_loc(b(2)))) error stop 1
    call c_f_pointer(cp, q, [2])
    q(1) = 99
    if (any(b /= [10, 99, 30, 40])) error stop 2
    if (loc(b(2:3)) /= transfer(cp, 0_8)) error stop 3

    a = "abc"
    if (.not. c_associated(c_loc(a(2:3)), c_loc(a(2)))) error stop 4

    print *, "OK"
end program
