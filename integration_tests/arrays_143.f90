module arrays_143_mod
    use, intrinsic :: iso_fortran_env, only: dp => real64
    implicit none
contains
    subroutine assign_ctors(pos, lower, upper)
        real(dp), intent(in) :: pos(3, 4)
        real(dp), intent(out) :: lower(2), upper(2)
        lower = [minval(pos(1, :)), minval(pos(2, :))]
        upper = [maxval(pos(1, :)), maxval(pos(2, :))]
    end subroutine assign_ctors

    subroutine swap_via_ctor(v)
        real(dp), intent(inout) :: v(2)
        v = [v(2), v(1)]
    end subroutine swap_via_ctor

    subroutine expr_ctor(first, row_lo, y)
        integer, intent(inout) :: first(2)
        integer, intent(in) :: row_lo, y
        first = min(first, [row_lo, y])
    end subroutine expr_ctor

    subroutine consume2(xy, res)
        real(dp), intent(in) :: xy(2)
        real(dp), intent(out) :: res
        res = xy(1) + 2.0_dp * xy(2)
    end subroutine consume2

    subroutine call_with_ctor_and_expr(a, b, x, r1, r2)
        real(dp), intent(in) :: a, b, x(2)
        real(dp), intent(out) :: r1, r2
        call consume2([a + 1.0_dp, b + 2.0_dp], r1)
        call consume2(x + 1.0_dp, r2)
    end subroutine call_with_ctor_and_expr

    subroutine associate_in_loop(mat, out_sum)
        integer, intent(in) :: mat(4, 10)
        integer, intent(out) :: out_sum(3)
        integer :: i, rgb(3)
        out_sum = 0
        do i = 1, 10
            associate(samples => mat(:, i))
                rgb = [sum(samples), sum(samples * 2), sum(samples * 3)]
                out_sum = out_sum + (rgb + 1)
            end associate
        end do
    end subroutine associate_in_loop

    recursive function rec_ctor(n, x) result(res)
        integer, intent(in) :: n
        real(dp), intent(in) :: x(2)
        real(dp) :: res(2)
        if (n <= 0) then
            res = [x(1), x(2)]
        else
            res = rec_ctor(n - 1, [x(2), x(1) + 1.0_dp])
        end if
    end function rec_ctor
end module arrays_143_mod

program arrays_143
    use arrays_143_mod
    implicit none
    real(dp) :: pos(3, 4), lower(2), upper(2), v(2), r1, r2, rec_res(2)
    real(dp), allocatable :: dyn(:)
    integer :: first(2), mat(4, 10), out_sum(3), i, j

    pos = reshape([1.0_dp, 2.0_dp, 3.0_dp, &
                   4.0_dp, -1.0_dp, 0.0_dp, &
                   -2.0_dp, 5.0_dp, 1.0_dp, &
                   0.5_dp, 0.5_dp, 0.5_dp], [3, 4])
    call assign_ctors(pos, lower, upper)
    if (abs(lower(1) - (-2.0_dp)) > 1e-12_dp) error stop
    if (abs(lower(2) - (-1.0_dp)) > 1e-12_dp) error stop
    if (abs(upper(1) - 4.0_dp) > 1e-12_dp) error stop
    if (abs(upper(2) - 5.0_dp) > 1e-12_dp) error stop

    v = [3.0_dp, 7.0_dp]
    call swap_via_ctor(v)
    if (abs(v(1) - 7.0_dp) > 1e-12_dp .or. abs(v(2) - 3.0_dp) > 1e-12_dp) error stop

    first = [10, 20]
    call expr_ctor(first, 5, 25)
    if (first(1) /= 5 .or. first(2) /= 20) error stop

    call call_with_ctor_and_expr(1.0_dp, 2.0_dp, [10.0_dp, 20.0_dp], r1, r2)
    if (abs(r1 - 10.0_dp) > 1e-12_dp) error stop
    if (abs(r2 - 53.0_dp) > 1e-12_dp) error stop

    do j = 1, 10
        do i = 1, 4
            mat(i, j) = i + j
        end do
    end do
    call associate_in_loop(mat, out_sum)
    if (out_sum(1) /= 330 .or. out_sum(2) /= 650 .or. out_sum(3) /= 970) error stop

    rec_res = rec_ctor(4, [1.0_dp, 2.0_dp])
    if (abs(rec_res(1) - 3.0_dp) > 1e-12_dp .or. abs(rec_res(2) - 4.0_dp) > 1e-12_dp) error stop

    allocate(dyn(2))
    dyn = [v(1) + 1.0_dp, v(2) + 2.0_dp]
    if (size(dyn) /= 2) error stop
    if (abs(dyn(1) - 8.0_dp) > 1e-12_dp .or. abs(dyn(2) - 5.0_dp) > 1e-12_dp) error stop

    print *, "ok"
end program arrays_143
