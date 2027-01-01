! Passing non-contiguous (strided, negative-stride, 2D subarray, row-slice)
! assumed-type assumed-shape dummies `type(*) :: x(:)` / `x(:, :)` on to an
! assumed-type assumed-size dummy `type(*) :: buf(*)` (both non-bind(c) and
! bind(c)) must copy-in non-contiguous elements in array element order using
! runtime `elem_len` and copy-out when the dummy is not `intent(in)`.
module assumed_type_13_mod
    use, intrinsic :: iso_c_binding, only: c_int, c_double, c_char, c_loc, c_f_pointer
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
        if (n == 0) then
            select case (tag)
            case (tag_int)
                call c_f_pointer(c_loc(res), ir)
                ir = 0
            case (tag_real64)
                call c_f_pointer(c_loc(res), dr)
                dr = 0.0d0
            end select
            return
        end if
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

    subroutine buf_check_order_int(buf, n, expected)
        type(*), intent(in), target :: buf(*)
        integer, intent(in) :: n
        integer(c_int), intent(in) :: expected(n)
        integer(c_int), pointer :: ib(:)
        call c_f_pointer(c_loc(buf), ib, [n])
        if (any(ib /= expected)) error stop 101
    end subroutine

    subroutine buf_check_chars(buf, n, expected)
        type(*), intent(in), target :: buf(*)
        integer, intent(in) :: n
        character(len=3, kind=c_char), intent(in) :: expected(n)
        character(len=3, kind=c_char), pointer :: cb(:)
        call c_f_pointer(c_loc(buf), cb, [n])
        if (any(cb /= expected)) error stop 102
    end subroutine

    subroutine buf_scale_int(buf, n, factor)
        type(*), intent(inout), target :: buf(*)
        integer, intent(in) :: n
        integer(c_int), intent(in) :: factor
        integer(c_int), pointer :: ib(:)
        call c_f_pointer(c_loc(buf), ib, [n])
        ib = ib * factor
    end subroutine

    subroutine buf_add_int_unspec(buf, n, delta)
        type(*), target :: buf(*)
        integer, intent(in) :: n
        integer(c_int), intent(in) :: delta
        integer(c_int), pointer :: ib(:)
        call c_f_pointer(c_loc(buf), ib, [n])
        ib = ib + delta
    end subroutine

    subroutine buf_scale_real64_bindc(buf, n, factor) bind(c)
        type(*), intent(inout), target :: buf(*)
        integer(c_int), value :: n
        real(c_double), value :: factor
        real(c_double), pointer :: db(:)
        call c_f_pointer(c_loc(buf), db, [n])
        db = db * factor
    end subroutine

    subroutine sum_shape(x, tag, res)
        type(*), intent(in), target :: x(:)
        integer, intent(in) :: tag
        type(*), intent(inout), target :: res
        call buf_sum(x, size(x), tag, res)
    end subroutine

    subroutine sum_shape_bindc_callee(x, tag, res)
        type(*), intent(in), target :: x(:)
        integer(c_int), intent(in) :: tag
        type(*), intent(inout), target :: res
        call buf_sum_bindc(x, int(size(x), c_int), tag, res)
    end subroutine

    subroutine sum_shape_bindc_caller(x, tag, res) bind(c)
        type(*), intent(in), target :: x(:)
        integer(c_int), value :: tag
        type(*), intent(inout), target :: res
        call buf_sum_bindc(x, int(size(x), c_int), tag, res)
    end subroutine

    subroutine sum_shape_2d(x, tag, res)
        type(*), intent(in), target :: x(:, :)
        integer, intent(in) :: tag
        type(*), intent(inout), target :: res
        call buf_sum(x, size(x), tag, res)
    end subroutine

    subroutine check_order_1d(x, expected)
        type(*), intent(in), target :: x(:)
        integer(c_int), intent(in) :: expected(:)
        call buf_check_order_int(x, size(x), expected)
    end subroutine

    subroutine check_order_2d(x, expected)
        type(*), intent(in), target :: x(:, :)
        integer(c_int), intent(in) :: expected(:)
        call buf_check_order_int(x, size(x), expected)
    end subroutine

    subroutine check_chars_1d(x, expected)
        type(*), intent(in), target :: x(:)
        character(len=3, kind=c_char), intent(in) :: expected(:)
        call buf_check_chars(x, size(x), expected)
    end subroutine

    subroutine scale_shape_int(x, factor)
        type(*), intent(inout), target :: x(:)
        integer(c_int), intent(in) :: factor
        call buf_scale_int(x, size(x), factor)
    end subroutine

    subroutine add_shape_int_unspec(x, delta)
        type(*), target :: x(:)
        integer(c_int), intent(in) :: delta
        call buf_add_int_unspec(x, size(x), delta)
    end subroutine

    subroutine scale_shape_2d_int(x, factor)
        type(*), intent(inout), target :: x(:, :)
        integer(c_int), intent(in) :: factor
        call buf_scale_int(x, size(x), factor)
    end subroutine

    subroutine scale_shape_real64_bindc(x, factor)
        type(*), intent(inout), target :: x(:)
        real(c_double), intent(in) :: factor
        call buf_scale_real64_bindc(x, int(size(x), c_int), factor)
    end subroutine

    subroutine fwd_two_hops_sum(a, tag, res)
        type(*), intent(in), target :: a(:)
        integer, intent(in) :: tag
        type(*), intent(inout), target :: res
        call sum_shape(a, tag, res)
    end subroutine

    subroutine fwd_two_hops_scale(a, factor)
        type(*), intent(inout), target :: a(:)
        integer(c_int), intent(in) :: factor
        call scale_shape_int(a, factor)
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

    subroutine opt_fwd_shape_bindc(x, out) bind(c)
        type(*), intent(in), target, optional :: x(:)
        integer(c_int), intent(out) :: out
        if (present(x)) then
            call opt_leaf(x, int(size(x)), out)
        else
            call opt_leaf(n=0, out=out)
        end if
    end subroutine

end module assumed_type_13_mod

program assumed_type_13
    use assumed_type_13_mod
    implicit none

    integer(c_int), target :: w(6) = [1, 2, 3, 4, 5, 6]
    real(c_double), target :: d(6) = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0]
    type(pair_t), target :: pairs(6) = [ &
        pair_t(1, 10), pair_t(2, 20), pair_t(3, 30), &
        pair_t(4, 40), pair_t(5, 50), pair_t(6, 60)]
    character(len=3, kind=c_char), target :: s(5) = ['aaa', 'bbb', 'ccc', 'ddd', 'eee']
    integer(c_int), target :: m(3, 4)
    integer(c_int), target :: is
    real(c_double), target :: ds
    type(pair_t), target :: ps
    integer :: i

    m = reshape([(int(i, c_int), i = 1, 12)], [3, 4])

    ! 1D strided integer(c_int) (zero and non-zero start offsets)
    call sum_shape(w(1:6:2), tag_int, is)
    if (is /= 9) error stop 1
    call sum_shape(w(2:6:2), tag_int, is)
    if (is /= 12) error stop 2
    call check_order_1d(w(1:6:2), [1_c_int, 3_c_int, 5_c_int])

    ! 1D negative stride
    call check_order_1d(w(5:1:-2), [5_c_int, 3_c_int, 1_c_int])
    call sum_shape(w(6:2:-2), tag_int, is)
    if (is /= 12) error stop 3

    ! 1D strided real(c_double) (elem_len = 8)
    call sum_shape(d(1:6:2), tag_real64, ds)
    if (abs(ds - 9.0d0) > 1.0d-12) error stop 4
    call sum_shape(d(2:6:2), tag_real64, ds)
    if (abs(ds - 12.0d0) > 1.0d-12) error stop 5

    ! 1D strided derived type
    call sum_shape(pairs(1:6:2), tag_pair, ps)
    if (ps%a /= 9 .or. ps%b /= 90) error stop 6

    ! 1D strided character array
    call check_chars_1d(s(1:5:2), [character(len=3, kind=c_char) :: 'aaa', 'ccc', 'eee'])

    ! 1D strided to bind(c) buf(*) callee (and from bind(c) assumed-shape caller)
    call sum_shape_bindc_callee(w(1:6:2), tag_int, is)
    if (is /= 9) error stop 7
    call sum_shape_bindc_callee(d(2:6:2), tag_real64, ds)
    if (abs(ds - 12.0d0) > 1.0d-12) error stop 8
    call sum_shape_bindc_caller(w(1:6:2), tag_int, is)
    if (is /= 9) error stop 9
    call sum_shape_bindc_caller(d(1:6:2), tag_real64, ds)
    if (abs(ds - 9.0d0) > 1.0d-12) error stop 10

    ! 2D non-contiguous slices: row slice (1D) and 2D strided subarray
    ! m = [[1,4,7,10], [2,5,8,11], [3,6,9,12]] (rows x cols)
    call check_order_1d(m(2, :), [2_c_int, 5_c_int, 8_c_int, 11_c_int])
    call sum_shape(m(2, :), tag_int, is)
    if (is /= 26) error stop 11

    call check_order_2d(m(1:3:2, 1:4:2), [1_c_int, 3_c_int, 7_c_int, 9_c_int])
    call sum_shape_2d(m(1:3:2, 1:4:2), tag_int, is)
    if (is /= 20) error stop 12

    call check_order_2d(m(1:2, 2:4), [4_c_int, 5_c_int, 7_c_int, 8_c_int, 10_c_int, 11_c_int])

    ! Multi-hop forwarding: type(*) a(:) -> type(*) b(:) -> type(*) buf(*)
    call fwd_two_hops_sum(w(2:6:2), tag_int, is)
    if (is /= 12) error stop 13

    ! Zero-sized slices (1D and 2D with non-zero earlier extent)
    call sum_shape(w(4:2), tag_int, is)
    if (is /= 0) error stop 14
    call sum_shape_2d(m(1:3:2, 3:1), tag_int, is)
    if (is /= 0) error stop 25

    ! Optional present (strided) and absent (non-bind(c) and bind(c))
    call opt_fwd_shape(w(1:6:2), is)
    if (is /= 9) error stop 15
    call opt_fwd_shape(out=is)
    if (is /= -1) error stop 16
    call opt_fwd_shape_bindc(w(1:6:2), is)
    if (is /= 9) error stop 26
    call opt_fwd_shape_bindc(out=is)
    if (is /= -1) error stop 27

    ! Copy-out: mutating strided 1D integer via intent(inout) and unspecified intent
    call scale_shape_int(w(1:6:2), 10_c_int)
    if (any(w /= [10, 2, 30, 4, 50, 6])) error stop 17

    call add_shape_int_unspec(w(5:1:-2), 1_c_int)
    if (any(w /= [11, 2, 31, 4, 51, 6])) error stop 18

    ! Copy-out: mutating strided 1D real64 via bind(c) intent(inout)
    call scale_shape_real64_bindc(d(2:6:2), 2.0d0)
    if (any(abs(d - [1.0d0, 4.0d0, 3.0d0, 8.0d0, 5.0d0, 12.0d0]) > 1.0d-12)) error stop 19

    ! Copy-out: mutating strided 2D integer subarray
    call scale_shape_2d_int(m(1:3:2, 1:4:2), 10_c_int)
    if (m(1, 1) /= 10 .or. m(2, 1) /= 2 .or. m(3, 1) /= 30) error stop 20
    if (m(1, 2) /= 4  .or. m(2, 2) /= 5 .or. m(3, 2) /= 6)  error stop 21
    if (m(1, 3) /= 70 .or. m(2, 3) /= 8 .or. m(3, 3) /= 90) error stop 22
    if (m(1, 4) /= 10 .or. m(2, 4) /= 11 .or. m(3, 4) /= 12) error stop 23

    ! Copy-out through two hops
    call fwd_two_hops_scale(w(2:6:2), 5_c_int)
    if (any(w /= [11, 10, 31, 20, 51, 30])) error stop 24

    print *, "ok"
end program assumed_type_13
