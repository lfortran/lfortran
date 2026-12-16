module arrays_op_37_m1
    implicit none
    integer :: lb = 3
end module arrays_op_37_m1

module arrays_op_37_m2
    implicit none
contains
    subroutine scale_arr(arr, b)
        use arrays_op_37_m1, only: lb
        implicit none
        integer, intent(in) :: b
        real, intent(inout) :: arr(b:, 1:, lb:)
        arr(b, 1, lb) = arr(b, 1, lb) * 10.0
    end subroutine scale_arr
end module arrays_op_37_m2

program arrays_op_37
    use arrays_op_37_m2, only: scale_arr
    implicit none
    real, allocatable :: a(:,:,:)
    allocate(a(2:3, 1:2, 3:4))
    a = 1.0
    call scale_arr(a(2:3, :, :), 2)
    print *, a(2, 1, 3)
    if (abs(a(2, 1, 3) - 10.0) > 1.0e-6) error stop
    deallocate(a)
end program arrays_op_37
