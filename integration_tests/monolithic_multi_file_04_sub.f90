subroutine mmf04_check_sub()
    use iso_c_binding, only: c_int
    use mmf04_mod, only: label, tags, elem_ptr, big_arr, gc, make_vec
    implicit none
    integer :: v(4)

    if (label /= "hello") error stop
    if (tags(1) /= "ab  " .or. tags(2) /= "cd  ") error stop
    if (.not. associated(elem_ptr)) error stop
    if (elem_ptr /= 2) error stop
    if (big_arr(1) /= 7 .or. big_arr(100000) /= 7) error stop
    if (gc /= 42_c_int) error stop
    v = make_vec(3)
    if (any(v /= 3)) error stop

    label = "world"
    tags(1) = "xy  "
    elem_ptr = 22
    big_arr(50000) = 13
    gc = 99_c_int
end subroutine mmf04_check_sub
