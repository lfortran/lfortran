subroutine mmf02_sub(arr, strided_sum)
    use mmf02_util, only: bump, sum_vec
    implicit none
    integer, intent(in) :: arr(6)
    integer, intent(out) :: strided_sum
    call bump(7)
    strided_sum = sum_vec(arr(1:6:2))
end subroutine mmf02_sub
