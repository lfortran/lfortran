program select_rank_60
    use iso_c_binding, only: c_ptr, c_loc, c_f_pointer, c_intptr_t
    implicit none

    type :: item_t
        integer :: x
    end type item_t

    integer, target :: s_val
    integer, target :: a1_val(4)
    integer, target :: a2_val(2, 3)

    type(item_t), target :: t1(2)
    type(item_t), target :: t2(2, 2)

    real, target :: r_buf(6)
    real, pointer :: rp0, rp1(:), rp2(:,:)

    integer, target :: i_buf(4)
    integer, pointer :: ip0, ip1(:), ip2(:,:)

    type(item_t), pointer :: tp0, tp1(:)

    s_val = 42
    a1_val = [10, 20, 30, 40]
    a2_val = reshape([1, 2, 3, 4, 5, 6], [2, 3])

    t1 = [item_t(11), item_t(22)]
    t2 = reshape([item_t(1), item_t(2), item_t(3), item_t(4)], [2, 2])

    call check_loc_class_star(s_val, loc(s_val))
    call check_loc_class_star(a1_val, loc(a1_val))
    call check_loc_class_star(a1_val(2:4), loc(a1_val(2)))
    call check_loc_class_star(a2_val, loc(a2_val))

    call check_loc_class_t(t1, loc(t1))
    call check_loc_class_t(t2, loc(t2))

    call check_loc_int(s_val, loc(s_val))
    call check_loc_int(a1_val, loc(a1_val))
    call check_loc_int(a1_val(2:4), loc(a1_val(2)))
    call check_loc_int(a2_val, loc(a2_val))

    r_buf = [1.0, 2.0, 3.0, 4.0, 5.0, 6.0]
    nullify(rp0, rp1, rp2)
    call get_data_real(c_loc(r_buf(1)), [6, 0], rp0)
    if (.not. associated(rp0)) error stop 1
    if (rp0 /= 1.0) error stop 2

    call get_data_real(c_loc(r_buf(1)), [6, 0], rp1)
    if (.not. associated(rp1)) error stop 3
    if (size(rp1) /= 6) error stop 4
    if (any(rp1 /= r_buf)) error stop 5

    call get_data_real(c_loc(r_buf(1)), [2, 3], rp2)
    if (.not. associated(rp2)) error stop 6
    if (any(shape(rp2) /= [2, 3])) error stop 7
    if (rp2(2, 3) /= 6.0) error stop 8

    call check_loc_real_ptr(rp0, loc(r_buf(1)))
    call check_loc_real_ptr(rp1, loc(r_buf(1)))
    call check_loc_real_ptr(rp2, loc(r_buf(1)))

    i_buf = [100, 200, 300, 400]
    nullify(ip0, ip1, ip2)
    call get_data_int(c_loc(i_buf(1)), [4, 0], ip0)
    if (.not. associated(ip0)) error stop 9
    if (ip0 /= 100) error stop 10

    call get_data_int(c_loc(i_buf(1)), [4, 0], ip1)
    if (.not. associated(ip1)) error stop 11
    if (any(ip1 /= i_buf)) error stop 12

    call get_data_int(c_loc(i_buf(1)), [2, 2], ip2)
    if (.not. associated(ip2)) error stop 13
    if (any(shape(ip2) /= [2, 2])) error stop 14
    if (ip2(2, 2) /= 400) error stop 15

    nullify(tp0, tp1)
    call get_data_item(c_loc(t1(1)), 2, tp0)
    if (.not. associated(tp0)) error stop 16
    if (tp0%x /= 11) error stop 17

    call get_data_item(c_loc(t1(1)), 2, tp1)
    if (.not. associated(tp1)) error stop 18
    if (size(tp1) /= 2) error stop 19
    if (tp1(2)%x /= 22) error stop 20

    print *, "ok"

contains

    subroutine check_loc_class_star(val, expected_loc)
        class(*), intent(in) :: val(..)
        integer(c_intptr_t), intent(in) :: expected_loc
        integer(c_intptr_t) :: ptrval
        select rank (val)
        rank (0)
            ptrval = loc(val)
        rank (1)
            ptrval = loc(val)
        rank (2)
            ptrval = loc(val)
        rank default
            error stop 100
        end select
        if (ptrval /= expected_loc) error stop 101
    end subroutine check_loc_class_star

    subroutine check_loc_class_t(val, expected_loc)
        class(item_t), intent(in) :: val(..)
        integer(c_intptr_t), intent(in) :: expected_loc
        integer(c_intptr_t) :: ptrval
        select rank (val)
        rank (0)
            ptrval = loc(val)
        rank (1)
            ptrval = loc(val)
        rank (2)
            ptrval = loc(val)
        rank default
            error stop 110
        end select
        if (ptrval /= expected_loc) error stop 111
    end subroutine check_loc_class_t

    subroutine check_loc_int(val, expected_loc)
        integer, intent(in) :: val(..)
        integer(c_intptr_t), intent(in) :: expected_loc
        integer(c_intptr_t) :: ptrval
        select rank (val)
        rank (0)
            ptrval = loc(val)
        rank (1)
            ptrval = loc(val)
        rank (2)
            ptrval = loc(val)
        rank default
            error stop 120
        end select
        if (ptrval /= expected_loc) error stop 121
    end subroutine check_loc_int

    subroutine check_loc_real_ptr(val, expected_loc)
        real, pointer, intent(in) :: val(..)
        integer(c_intptr_t), intent(in) :: expected_loc
        integer(c_intptr_t) :: ptrval
        select rank (val)
        rank (0)
            ptrval = loc(val)
        rank (1)
            ptrval = loc(val)
        rank (2)
            ptrval = loc(val)
        rank default
            error stop 130
        end select
        if (ptrval /= expected_loc) error stop 131
    end subroutine check_loc_real_ptr

    subroutine get_data_real(cptr, shp, ptr)
        type(c_ptr), intent(in) :: cptr
        integer, intent(in) :: shp(2)
        real, pointer, intent(out) :: ptr(..)
        select rank (ptr)
        rank (0)
            call c_f_pointer(cptr, ptr)
        rank (1)
            call c_f_pointer(cptr, ptr, [shp(1)])
        rank (2)
            call c_f_pointer(cptr, ptr, shp(1:2))
        rank default
            error stop 140
        end select
    end subroutine get_data_real

    subroutine get_data_int(cptr, shp, ptr)
        type(c_ptr), intent(in) :: cptr
        integer, intent(in) :: shp(2)
        integer, pointer, intent(out) :: ptr(..)
        select rank (ptr)
        rank (0)
            call c_f_pointer(cptr, ptr)
        rank (1)
            call c_f_pointer(cptr, ptr, [shp(1)])
        rank (2)
            call c_f_pointer(cptr, ptr, shp(1:2))
        rank default
            error stop 150
        end select
    end subroutine get_data_int

    subroutine get_data_item(cptr, n, ptr)
        type(c_ptr), intent(in) :: cptr
        integer, intent(in) :: n
        type(item_t), pointer, intent(out) :: ptr(..)
        select rank (ptr)
        rank (0)
            call c_f_pointer(cptr, ptr)
        rank (1)
            call c_f_pointer(cptr, ptr, [n])
        rank default
            error stop 160
        end select
    end subroutine get_data_item

end program select_rank_60
