program c_ptr_param_array_01
    use iso_c_binding, only: c_associated
    use c_ptr_param_array_01_m1, only: ptrs, fptrs, holders
    use c_ptr_param_array_01_m2, only: check_with_assumed_shape, check_array_ops
    implicit none
    integer :: i

    if (c_associated(ptrs(1))) error stop 1
    if (c_associated(ptrs(2))) error stop 2
    if (c_associated(fptrs(1))) error stop 3
    if (c_associated(fptrs(2))) error stop 4
    if (c_associated(holders(1)%p)) error stop 5
    if (c_associated(holders(2)%fp)) error stop 6

    do i = 1, 2
        if (c_associated(ptrs(i))) error stop 7
        if (c_associated(fptrs(i))) error stop 8
        if (c_associated(holders(i)%p)) error stop 9
        if (c_associated(holders(i)%fp)) error stop 10
        call check_array_ops(i)
    end do

    call check_with_assumed_shape([1, 2, 3])
    print *, "ok"
end program c_ptr_param_array_01
