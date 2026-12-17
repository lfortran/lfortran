module arrays_reshape_69_mod
    implicit none
contains
    pure subroutine block_transpose_d(extent_out, extent_in, rows, cols)
        real(8), dimension(:), intent(out), target :: extent_out
        real(8), dimension(:), intent(in), target :: extent_in
        integer, intent(in) :: rows, cols
        extent_out(1:rows*cols) = reshape(transpose( &
            reshape(extent_in(1:rows*cols), (/rows, cols/))), (/rows*cols/))
    end subroutine

    pure subroutine block_transpose_offset(out_arr, in_arr, d0, s0, rows, cols)
        integer, dimension(:), intent(inout) :: out_arr
        integer, dimension(:), intent(in) :: in_arr
        integer, intent(in) :: d0, s0, rows, cols
        out_arr(d0:d0 + rows*cols - 1) = reshape(transpose( &
            reshape(in_arr(s0:s0 + rows*cols - 1), [rows, cols])), [rows*cols])
    end subroutine
end module

program arrays_reshape_69
    use arrays_reshape_69_mod
    implicit none
    real(8) :: a(6), b(6), expected_r(6)
    integer :: ia(10), ib(10), i, r, c, idx
    complex(8) :: ca(6), cb(6)

    a = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0]
    b = -1.0d0
    call block_transpose_d(b, a, 2, 3)
    expected_r = [1.0d0, 3.0d0, 5.0d0, 2.0d0, 4.0d0, 6.0d0]
    if (any(abs(b - expected_r) > 1.0d-14)) error stop 1

    ! 0-size edge case
    b = 99.0d0
    call block_transpose_d(b, a, 0, 3)
    if (any(b /= 99.0d0)) error stop 2

    ! Offset section view
    do i = 1, 10
        ia(i) = i * 10
    end do
    ib = 0
    call block_transpose_offset(ib, ia, 3, 2, 3, 2)
    ! Source slice: ia(2:7) = [20, 30, 40, 50, 60, 70] as 3x2:
    ! col1=[20,30,40], col2=[50,60,70] -> transpose 2x3:
    ! col1=[20,50], col2=[30,60], col3=[40,70]
    if (ib(1) /= 0 .or. ib(2) /= 0) error stop 3
    if (any(ib(3:8) /= [20, 50, 30, 60, 40, 70])) error stop 4
    if (ib(9) /= 0 .or. ib(10) /= 0) error stop 5

    ! Whole-array complex with constant shape
    do i = 1, 6
        ca(i) = cmplx(real(i, 8), real(-i, 8), kind=8)
    end do
    cb = reshape(transpose(reshape(ca, [2, 3])), [6])
    idx = 0
    do r = 1, 2
        do c = 1, 3
            idx = idx + 1
            if (cb(idx) /= ca((c - 1)*2 + r)) error stop 6
        end do
    end do

    print *, "ok"
end program
