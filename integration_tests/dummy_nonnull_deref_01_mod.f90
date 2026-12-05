module dummy_nonnull_deref_01_mod
    implicit none

    type :: point_t
        real(8) :: x
        real(8) :: y
    end type point_t

contains

    subroutine update_scalars(i, r, c, flag)
        integer, intent(inout) :: i
        real(8), intent(inout) :: r
        complex(8), intent(inout) :: c
        logical, intent(inout) :: flag
        i = i + 3
        r = r * 2.0d0
        c = c + cmplx(1.0d0, -2.0d0, kind=8)
        flag = .not. flag
    end subroutine update_scalars

    real(8) function point_norm2(p) result(res)
        type(point_t), intent(in) :: p
        res = p%x * p%x + p%y * p%y
    end function point_norm2

    real(8) function poly_sum(p) result(res)
        class(point_t), intent(in) :: p
        res = p%x + p%y
    end function poly_sum

    subroutine scale_and_sum(a, factor, total)
        real(8), intent(inout) :: a(:)
        real(8), intent(in) :: factor
        real(8), intent(out) :: total
        integer :: k
        total = 0.0d0
        do k = 1, size(a)
            a(k) = a(k) * factor
            total = total + a(k)
        end do
    end subroutine scale_and_sum

    subroutine check_allocatable(arr, val, was_alloc)
        real(8), allocatable, intent(inout) :: arr(:)
        integer, allocatable, intent(inout) :: val
        logical, intent(out) :: was_alloc
        was_alloc = allocated(arr) .and. allocated(val)
        if (.not. allocated(arr)) then
            allocate(arr(3))
            arr = [1.0d0, 2.0d0, 3.0d0]
        end if
        if (.not. allocated(val)) then
            allocate(val)
            val = 42
        end if
    end subroutine check_allocatable

    integer function check_optionals(opt_i, opt_r, opt_l, opt_p, opt_a) result(mask)
        integer, intent(in), optional :: opt_i
        real(8), intent(in), optional :: opt_r
        logical, intent(in), optional :: opt_l
        type(point_t), intent(in), optional :: opt_p
        real(8), intent(in), optional :: opt_a(:)
        mask = 0
        if (present(opt_i)) then
            if (opt_i == 7) mask = mask + 1
        end if
        if (present(opt_r)) then
            if (abs(opt_r - 3.5d0) < 1.0d-12) mask = mask + 2
        end if
        if (present(opt_l)) then
            if (opt_l) mask = mask + 4
        end if
        if (present(opt_p)) then
            if (abs(opt_p%x - 3.0d0) < 1.0d-12 .and. &
                abs(opt_p%y - 4.0d0) < 1.0d-12) mask = mask + 8
        end if
        if (present(opt_a)) then
            if (size(opt_a) == 3 .and. abs(sum(opt_a) - 6.0d0) < 1.0d-12) then
                mask = mask + 16
            end if
        end if
    end function check_optionals

    real(8) function helper_chain(p, a) result(res)
        type(point_t), intent(in) :: p
        real(8), intent(in) :: a(:)
        res = point_norm2(p) + sum(a)
    end function helper_chain

end module dummy_nonnull_deref_01_mod
