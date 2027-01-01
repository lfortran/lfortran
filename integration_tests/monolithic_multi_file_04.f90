program monolithic_multi_file_04
    use iso_c_binding, only: c_int
    use mmf04_mod, only: label, tags, base_arr, elem_ptr, big_arr, gc, make_vec
    implicit none
    interface
        subroutine mmf04_check_sub()
        end subroutine mmf04_check_sub
    end interface
    integer :: v(3)

    if (.not. associated(elem_ptr) .or. elem_ptr /= 2) error stop
    if (big_arr(1) /= 7 .or. big_arr(100000) /= 7 .or. gc /= 42_c_int) error stop
    call mmf04_check_sub()
    if (label /= "world") error stop
    if (tags(1) /= "xy  " .or. tags(2) /= "cd  ") error stop
    if (base_arr(2) /= 22 .or. elem_ptr /= 22) error stop
    if (big_arr(50000) /= 13 .or. gc /= 99_c_int) error stop
    v = make_vec(2)
    if (sum(v) /= 6) error stop
    print *, "ok"
end program monolithic_multi_file_04
