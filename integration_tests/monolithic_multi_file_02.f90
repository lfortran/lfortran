program monolithic_multi_file_02
    use mmf02_util, only: peek, sum_vec
    implicit none
    interface
        subroutine mmf02_sub(arr, strided_sum)
            integer, intent(in) :: arr(6)
            integer, intent(out) :: strided_sum
        end subroutine mmf02_sub
    end interface
    integer :: arr(6), s_contig, s_strided

    arr = [1, 2, 3, 4, 5, 6]
    s_contig = sum_vec(arr)
    call mmf02_sub(arr, s_strided)
    if (peek() /= 12) error stop
    if (s_contig /= 21) error stop
    if (s_strided /= 9) error stop
    print *, "ok"
end program monolithic_multi_file_02
