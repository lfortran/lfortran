! Passing assumed-type assumed-shape `type(*) :: x(:)` / `x(:, :)` (contiguous)
! and scalar `type(*) :: x` dummies on to an assumed-type assumed-size dummy
! `type(*) :: buf(*)` (both non-bind(c) and bind(c)) must pass the raw data
! address rather than the internal polymorphic box address.
module assumed_type_12_mod
    use, intrinsic :: iso_c_binding, only: c_int, c_double, c_loc, c_f_pointer
    implicit none

    integer, parameter :: tag_int = 1, tag_real64 = 2, tag_pair = 3

    type, bind(c) :: pair_t
        integer(c_int) :: a, b
    end type

contains

    subroutine buf_sum(buf, n, tag, res)
        type(*), intent(in), target :: buf(*)
        integer, intent(in) :: n, tag
        type(*), intent(inout), target :: res
        integer(c_int), pointer :: ib(:), ir
        real(c_double), pointer :: db(:), dr
        type(pair_t), pointer :: pb(:), pr
        select case (tag)
        case (tag_int)
            call c_f_pointer(c_loc(buf), ib, [n])
            call c_f_pointer(c_loc(res), ir)
            ir = sum(ib)
        case (tag_real64)
            call c_f_pointer(c_loc(buf), db, [n])
            call c_f_pointer(c_loc(res), dr)
            dr = sum(db)
        case (tag_pair)
            call c_f_pointer(c_loc(buf), pb, [n])
            call c_f_pointer(c_loc(res), pr)
            pr%a = sum(pb(:)%a)
            pr%b = sum(pb(:)%b)
        end select
    end subroutine

    subroutine buf_sum_bindc(buf, n, tag, res) bind(c)
        type(*), intent(in), target :: buf(*)
        integer(c_int), value :: n, tag
        type(*), intent(inout), target :: res
        integer(c_int), pointer :: ib(:), ir
        real(c_double), pointer :: db(:), dr
        select case (tag)
        case (tag_int)
            call c_f_pointer(c_loc(buf), ib, [n])
            call c_f_pointer(c_loc(res), ir)
            ir = sum(ib)
        case (tag_real64)
            call c_f_pointer(c_loc(buf), db, [n])
            call c_f_pointer(c_loc(res), dr)
            dr = sum(db)
        end select
    end subroutine

    subroutine sum_shape(x, tag, res)
        type(*), intent(in), target :: x(:)
        integer, intent(in) :: tag
        type(*), intent(inout), target :: res
        call buf_sum(x, size(x), tag, res)
    end subroutine

    subroutine sum_shape_bindc(x, tag, res)
        type(*), intent(in), target :: x(:)
        integer(c_int), intent(in) :: tag
        type(*), intent(inout), target :: res
        call buf_sum_bindc(x, int(size(x), c_int), tag, res)
    end subroutine

    subroutine sum_shape_2d(x, tag, res)
        type(*), intent(in), target :: x(:, :)
        integer, intent(in) :: tag
        type(*), intent(inout), target :: res
        call buf_sum(x, size(x), tag, res)
    end subroutine

    subroutine sum_scalar(x, tag, res)
        type(*), intent(in), target :: x
        integer, intent(in) :: tag
        type(*), intent(inout), target :: res
        call buf_sum(x, 1, tag, res)
    end subroutine

    subroutine sum_scalar_bindc(x, tag, res)
        type(*), intent(in), target :: x
        integer(c_int), intent(in) :: tag
        type(*), intent(inout), target :: res
        call buf_sum_bindc(x, 1_c_int, tag, res)
    end subroutine

    subroutine sum_assumed_size(x, n, tag, res)
        type(*), intent(in), target :: x(*)
        integer, intent(in) :: n, tag
        type(*), intent(inout), target :: res
        call buf_sum(x, n, tag, res)
    end subroutine

    subroutine opt_leaf(buf, n, out)
        type(*), intent(in), target, optional :: buf(*)
        integer, intent(in) :: n
        integer(c_int), intent(out) :: out
        integer(c_int), pointer :: ib(:)
        if (present(buf)) then
            call c_f_pointer(c_loc(buf), ib, [n])
            out = sum(ib)
        else
            out = -1
        end if
    end subroutine

    subroutine opt_fwd_shape(x, out)
        type(*), intent(in), target, optional :: x(:)
        integer(c_int), intent(out) :: out
        if (present(x)) then
            call opt_leaf(x, size(x), out)
        else
            call opt_leaf(n=0, out=out)
        end if
    end subroutine

    subroutine opt_fwd_scalar(x, out)
        type(*), intent(in), target, optional :: x
        integer(c_int), intent(out) :: out
        call opt_leaf(x, 1, out)
    end subroutine

end module assumed_type_12_mod

program assumed_type_12
    use assumed_type_12_mod
    implicit none

    integer(c_int), target :: v(4) = [10, 20, 30, 40]
    integer(c_int), target :: m(2, 3) = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    real(c_double), target :: d(3) = [0.5d0, 1.5d0, 2.0d0]
    type(pair_t), target :: pairs(2) = [pair_t(1, 10), pair_t(2, 20)]
    integer(c_int), target :: is
    real(c_double), target :: ds
    type(pair_t), target :: ps

    ! 1D contiguous type(*) :: x(:) -> type(*) :: buf(*)
    call sum_shape(v, tag_int, is)
    if (is /= 100) error stop 1

    call sum_shape(d, tag_real64, ds)
    if (abs(ds - 4.0d0) > 1.0d-12) error stop 2

    call sum_shape(pairs, tag_pair, ps)
    if (ps%a /= 3 .or. ps%b /= 30) error stop 3

    ! Contiguous slice with non-zero starting element
    call sum_shape(v(2:4), tag_int, is)
    if (is /= 90) error stop 4

    ! 1D contiguous type(*) :: x(:) -> bind(c) type(*) :: buf(*)
    call sum_shape_bindc(v, tag_int, is)
    if (is /= 100) error stop 5

    call sum_shape_bindc(d, tag_real64, ds)
    if (abs(ds - 4.0d0) > 1.0d-12) error stop 6

    ! 2D contiguous type(*) :: x(:, :) -> type(*) :: buf(*)
    call sum_shape_2d(m, tag_int, is)
    if (is /= 21) error stop 7

    ! Scalar type(*) :: x -> type(*) :: buf(*) (non-bind(c) and bind(c))
    call sum_scalar(v(2), tag_int, is)
    if (is /= 20) error stop 8

    call sum_scalar(d(2), tag_real64, ds)
    if (abs(ds - 1.5d0) > 1.0d-12) error stop 9

    call sum_scalar(pairs(2), tag_pair, ps)
    if (ps%a /= 2 .or. ps%b /= 20) error stop 10

    call sum_scalar_bindc(v(3), tag_int, is)
    if (is /= 30) error stop 11

    ! Assumed-size type(*) :: x(*) -> type(*) :: buf(*) (must not double-unwrap)
    call sum_assumed_size(v, 4, tag_int, is)
    if (is /= 100) error stop 12

    ! Optional type(*) :: x(:) and scalar type(*) :: x -> optional type(*) :: buf(*)
    call opt_fwd_shape(v, is)
    if (is /= 100) error stop 13
    call opt_fwd_shape(out=is)
    if (is /= -1) error stop 14

    call opt_fwd_scalar(v(4), is)
    if (is /= 40) error stop 15
    call opt_fwd_scalar(out=is)
    if (is /= -1) error stop 16

    print *, "ok"
end program assumed_type_12
