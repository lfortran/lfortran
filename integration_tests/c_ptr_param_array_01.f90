program c_ptr_param_array_01
    use iso_c_binding, only: c_associated
    use c_ptr_param_array_01_m1, only: ptrs, ptrs3, fptrs, holder_t, holders, &
        node_holder_t, node_holders, check_cptr_arr
    use c_ptr_param_array_01_m2, only: check_with_assumed_shape, check_array_ops
    implicit none
    integer :: i
    type(holder_t) :: h_default
    type(node_holder_t) :: nh

    if (c_associated(ptrs(1))) error stop 1
    if (c_associated(ptrs(2))) error stop 2
    if (c_associated(fptrs(1))) error stop 3
    if (c_associated(fptrs(2))) error stop 4
    if (c_associated(holders(1)%p)) error stop 5
    if (c_associated(holders(2)%fp)) error stop 6
    if (c_associated(h_default%p)) error stop 11
    if (c_associated(h_default%fp)) error stop 12
    if (c_associated(h_default%pa(1)) .or. c_associated(h_default%pa(2))) error stop 13
    nh = node_holders(1)
    if (associated(nh%p)) error stop 14
    call check_cptr_arr(ptrs3(1:2))
    call check_cptr_arr(ptrs3(3:1:-2))

    do i = 1, 2
        if (c_associated(ptrs(i))) error stop 7
        if (c_associated(fptrs(i))) error stop 8
        if (c_associated(holders(i)%p)) error stop 9
        if (c_associated(holders(i)%fp)) error stop 10
        if (c_associated(holders(i)%pa(1)) .or. c_associated(holders(i)%pa(2))) error stop 15
        nh = node_holders(i)
        if (associated(nh%p)) error stop 16
        call check_array_ops(i)
    end do

    call check_with_assumed_shape([1, 2, 3])
    print *, "ok"
end program c_ptr_param_array_01
