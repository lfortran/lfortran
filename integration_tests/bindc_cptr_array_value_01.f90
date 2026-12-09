module bindc_cptr_array_value_01_mod
    use iso_c_binding, only: c_ptr, c_int, c_loc, c_f_pointer, c_associated
    implicit none
contains
    subroutine check_cptr_val(p, expected, expected_val) bind(c)
        type(c_ptr), value :: p
        type(c_ptr), value :: expected
        integer(c_int), value :: expected_val
        integer(c_int), pointer :: val
        if (.not. c_associated(p, expected)) error stop 1
        call c_f_pointer(p, val)
        if (val /= expected_val) error stop 2
    end subroutine check_cptr_val

    subroutine check_cptr_val_in(p, expected, expected_val) bind(c)
        type(c_ptr), value, intent(in) :: p
        type(c_ptr), value, intent(in) :: expected
        integer(c_int), value, intent(in) :: expected_val
        integer(c_int), pointer :: val
        if (.not. c_associated(p, expected)) error stop 3
        call c_f_pointer(p, val)
        if (val /= expected_val) error stop 4
    end subroutine check_cptr_val_in

    subroutine check_cptr_in(p, expected, expected_val) bind(c)
        type(c_ptr), intent(in) :: p
        type(c_ptr), value :: expected
        integer(c_int), value :: expected_val
        integer(c_int), pointer :: val
        if (.not. c_associated(p, expected)) error stop 9
        call c_f_pointer(p, val)
        if (val /= expected_val) error stop 10
    end subroutine check_cptr_in

    integer(c_int) function read_cptr_val(p) bind(c)
        type(c_ptr), value :: p
        integer(c_int), pointer :: val
        call c_f_pointer(p, val)
        read_cptr_val = val
    end function read_cptr_val

    subroutine swap_cptr_inout(p, new_p) bind(c)
        type(c_ptr), intent(inout) :: p
        type(c_ptr), value :: new_p
        p = new_p
    end subroutine swap_cptr_inout

    subroutine test_all()
        integer(c_int), target :: x1, x2, x3, x4
        integer(c_int) :: expected_arr(4)
        type(c_ptr), save :: save_1d(4)
        type(c_ptr) :: local_1d(4)
        type(c_ptr), save :: save_2d(2, 2)
        type(c_ptr) :: local_2d(2, 2)
        type(c_ptr), allocatable :: alloc_1d(:)
        type(c_ptr), allocatable :: alloc_2d(:,:)
        type(c_ptr) :: p1, p2, p3, p4
        integer :: i, j

        x1 = 11_c_int
        x2 = 22_c_int
        x3 = 33_c_int
        x4 = 44_c_int
        expected_arr = [11_c_int, 22_c_int, 33_c_int, 44_c_int]

        p1 = c_loc(x1)
        p2 = c_loc(x2)
        p3 = c_loc(x3)
        p4 = c_loc(x4)

        save_1d(1) = p1
        save_1d(2) = p2
        save_1d(3) = p3
        save_1d(4) = p4

        local_1d(1) = p1
        local_1d(2) = p2
        local_1d(3) = p3
        local_1d(4) = p4

        save_2d(1, 1) = p1
        save_2d(2, 1) = p2
        save_2d(1, 2) = p3
        save_2d(2, 2) = p4

        local_2d(1, 1) = p1
        local_2d(2, 1) = p2
        local_2d(1, 2) = p3
        local_2d(2, 2) = p4

        allocate(alloc_1d(4))
        alloc_1d(1) = p1
        alloc_1d(2) = p2
        alloc_1d(3) = p3
        alloc_1d(4) = p4

        allocate(alloc_2d(2, 2))
        alloc_2d(1, 1) = p1
        alloc_2d(2, 1) = p2
        alloc_2d(1, 2) = p3
        alloc_2d(2, 2) = p4

        ! 1D save & local fixed-size arrays (with and without intent(in), plus integer array element by value)
        do i = 1, 4
            call check_cptr_val(save_1d(i), local_1d(i), expected_arr(i))
            call check_cptr_val(local_1d(i), save_1d(i), expected_arr(i))
            call check_cptr_val_in(save_1d(i), local_1d(i), expected_arr(i))
            call check_cptr_in(save_1d(i), local_1d(i), expected_arr(i))
            call check_cptr_in(alloc_1d(i), save_1d(i), expected_arr(i))
            call check_cptr_val(alloc_1d(i), save_1d(i), expected_arr(i))
            if (read_cptr_val(save_1d(i)) /= expected_arr(i)) error stop 5
            if (read_cptr_val(alloc_1d(i)) /= expected_arr(i)) error stop 6
        end do

        ! 2D save, local, and allocatable arrays
        do j = 1, 2
            do i = 1, 2
                call check_cptr_val(save_2d(i, j), local_2d(i, j), expected_arr(i + 2*(j - 1)))
                call check_cptr_val(local_2d(i, j), save_2d(i, j), expected_arr(i + 2*(j - 1)))
                call check_cptr_in(local_2d(i, j), save_2d(i, j), expected_arr(i + 2*(j - 1)))
                call check_cptr_val(alloc_2d(i, j), save_2d(i, j), expected_arr(i + 2*(j - 1)))
                if (read_cptr_val(save_2d(i, j)) /= expected_arr(i + 2*(j - 1))) error stop 7
                if (read_cptr_val(alloc_2d(i, j)) /= expected_arr(i + 2*(j - 1))) error stop 8
            end do
        end do

        ! Non-VALUE intent(inout) must still pass by reference
        call swap_cptr_inout(save_1d(1), p4)
        call check_cptr_val(save_1d(1), p4, 44_c_int)
        call swap_cptr_inout(alloc_2d(1, 2), p1)
        call check_cptr_val(alloc_2d(1, 2), p1, 11_c_int)

        deallocate(alloc_1d, alloc_2d)
    end subroutine test_all
end module bindc_cptr_array_value_01_mod

program bindc_cptr_array_value_01
    use bindc_cptr_array_value_01_mod, only: test_all
    implicit none
    call test_all()
    print *, "ok"
end program bindc_cptr_array_value_01
