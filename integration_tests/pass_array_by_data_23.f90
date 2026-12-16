module pass_array_by_data_23_mod
    implicit none
contains
    subroutine scale_add(a, b, opt_c, res)
        real(8), intent(in) :: a(:), b(:)
        real(8), intent(inout), optional :: opt_c(:)
        real(8), intent(out) :: res
        integer :: i, idx(1)
        idx = maxloc(a)
        res = 0.0d0
        do i = 1, size(a)
            res = res + a(i) * b(i)
        end do
        if (present(opt_c)) then
            opt_c = opt_c + a(idx(1))
        end if
    end subroutine scale_add
end module pass_array_by_data_23_mod

program pass_array_by_data_23
    use pass_array_by_data_23_mod, only: scale_add
    implicit none
    real(8) :: a(8), b(8), c(8), res
    integer :: i
    do i = 1, 8
        a(i) = real(i, 8)
        b(i) = real(9 - i, 8)
        c(i) = 1.0d0
    end do
    ! Contiguous fast path with optional present
    call scale_add(a, b, c, res)
    if (abs(res - 120.0d0) > 1.0d-12) error stop 1
    if (any(abs(c - 9.0d0) > 1.0d-12)) error stop 2

    ! Contiguous fast path with optional absent
    call scale_add(a, b, res=res)
    if (abs(res - 120.0d0) > 1.0d-12) error stop 3

    ! Strided fallback path
    c = 1.0d0
    call scale_add(a(1:8:2), b(1:8:2), c(1:8:2), res)
    if (abs(res - (1.0d0*8.0d0 + 3.0d0*6.0d0 + 5.0d0*4.0d0 + 7.0d0*2.0d0)) > 1.0d-12) error stop 4
    if (abs(c(1) - 8.0d0) > 1.0d-12 .or. abs(c(2) - 1.0d0) > 1.0d-12) error stop 5
    print *, "ok"
end program pass_array_by_data_23
