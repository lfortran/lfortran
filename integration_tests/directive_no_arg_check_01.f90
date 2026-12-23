module directive_no_arg_check_01_mod
    use iso_c_binding
    implicit none

    type, bind(C) :: c_pair
        integer(c_int32_t) :: a
        real(c_double) :: b
    end type c_pair

    ! Unrecognized !dir$ directive hint ignored cleanly
    !dir$ ivdep

    interface
        ! Directive BEFORE declaration, mixed case, bind(C) TorchFort/MPI style
        real(c_float) function sum_f32_arr(buf, n) bind(C, name="sum_f32_c")
            import :: c_float, c_int32_t
            !gcc$ ATTRIBUTES NO_ARG_CHECK :: buf
            real(c_float), intent(in) :: buf(*)
            integer(c_int32_t), value :: n
        end function sum_f32_arr

        ! Directive AFTER declaration, unioned with !dir$ ignore_tkr
        real(c_double) function sum_f64_arr(buf, n) bind(C, name="sum_f64_c")
            import :: c_double, c_int32_t
            type(*), dimension(*), intent(in) :: buf
            !GCC$ attributes no_arg_check :: buf
            !dir$ ignore_tkr (tkr) buf
            integer(c_int32_t), value :: n
        end function sum_f64_arr

        ! Scalar dummy with no_arg_check
        real(c_double) function sum_f64_scalar(buf, n) bind(C, name="sum_f64_c")
            import :: c_double, c_int32_t, c_float
            real(c_float), intent(in) :: buf
            !GCC$ attributes no_arg_check :: buf
            integer(c_int32_t), value :: n
        end function sum_f64_scalar

        integer(c_int32_t) function sum_i32_arr(buf, n) bind(C, name="sum_i32_c")
            import :: c_int32_t, c_float
            real(c_float), intent(in) :: buf(*)
            !GCC$ attributes no_arg_check :: buf
            integer(c_int32_t), value :: n
        end function sum_i32_arr

        integer(c_int64_t) function sum_i64_arr(buf, n) bind(C, name="sum_i64_c")
            import :: c_int64_t, c_int32_t, c_float
            real(c_float), intent(in) :: buf(*)
            !GCC$ attributes no_arg_check :: buf
            integer(c_int32_t), value :: n
        end function sum_i64_arr

        ! Unspecified intent, intent(inout), and intent(out) for copy-in/copy-out
        subroutine scale_f64_unspec(buf, n, factor) bind(C, name="scale_f64_c")
            import :: c_double, c_int32_t, c_float
            real(c_float) :: buf(*)
            !GCC$ attributes no_arg_check :: buf
            integer(c_int32_t), value :: n
            real(c_double), value :: factor
        end subroutine scale_f64_unspec

        subroutine scale_f64_inout(buf, n, factor) bind(C, name="scale_f64_c")
            import :: c_double, c_int32_t, c_float
            real(c_float), intent(inout) :: buf(*)
            !GCC$ attributes no_arg_check :: buf
            integer(c_int32_t), value :: n
            real(c_double), value :: factor
        end subroutine scale_f64_inout

        subroutine scale_f64_scalar_inout(buf, n, factor) bind(C, name="scale_f64_c")
            import :: c_double, c_int32_t, c_float
            real(c_float), intent(inout) :: buf
            !GCC$ attributes no_arg_check :: buf
            integer(c_int32_t), value :: n
            real(c_double), value :: factor
        end subroutine scale_f64_scalar_inout

        subroutine fill_f64_out(buf, n, base) bind(C, name="fill_f64_c")
            import :: c_double, c_int32_t, c_float
            real(c_float), intent(inout) :: buf(*)
            !GCC$ attributes no_arg_check :: buf
            integer(c_int32_t), value :: n
            real(c_double), value :: base
        end subroutine fill_f64_out

        subroutine fill_f64_scalar_out(buf, n, base) bind(C, name="fill_f64_c")
            import :: c_double, c_int32_t, c_float
            real(c_float), intent(inout) :: buf
            !GCC$ attributes no_arg_check :: buf
            integer(c_int32_t), value :: n
            real(c_double), value :: base
        end subroutine fill_f64_scalar_out

        integer(c_int32_t) function check_chars_arr(buf, n) bind(C, name="check_chars_c")
            import :: c_int32_t, c_float
            real(c_float), intent(in) :: buf(*)
            !GCC$ attributes no_arg_check :: buf
            integer(c_int32_t), value :: n
        end function check_chars_arr

        integer(c_int32_t) function check_chars_scalar(buf, n) bind(C, name="check_chars_c")
            import :: c_int32_t, c_float
            real(c_float), intent(in) :: buf
            !GCC$ attributes no_arg_check :: buf
            integer(c_int32_t), value :: n
        end function check_chars_scalar

        subroutine modify_chars_arr(buf, n) bind(C, name="modify_chars_c")
            import :: c_int32_t, c_float
            real(c_float), intent(inout) :: buf(*)
            !GCC$ attributes no_arg_check :: buf
            integer(c_int32_t), value :: n
        end subroutine modify_chars_arr

        real(c_double) function sum_c_pair(buf, n) bind(C, name="sum_c_pair_c")
            import :: c_double, c_int32_t, c_float
            real(c_float), intent(in) :: buf(*)
            !GCC$ attributes no_arg_check :: buf
            integer(c_int32_t), value :: n
        end function sum_c_pair

        ! bind(C) sret struct-returning function
        type(c_pair) function make_c_pair(buf) bind(C, name="make_c_pair_c")
            import :: c_pair, c_float
            real(c_float), intent(in) :: buf
            !GCC$ attributes no_arg_check :: buf
        end function make_c_pair
    end interface

contains

    ! Non-bind(C) array dummy with no_arg_check
    subroutine fortran_scale_arr(buf, n, factor)
        real(c_float) :: buf(*)
        !GCC$ attributes no_arg_check :: buf
        integer(c_int32_t), intent(in) :: n
        real(c_double), intent(in) :: factor
        call scale_f64_unspec(buf, n, factor)
    end subroutine fortran_scale_arr

    ! Non-bind(C) scalar dummy with no_arg_check
    subroutine fortran_scale_scalar(buf, n, factor)
        real(c_float), intent(inout) :: buf
        !GCC$ attributes no_arg_check :: buf
        integer(c_int32_t), intent(in) :: n
        real(c_double), intent(in) :: factor
        call scale_f64_scalar_inout(buf, n, factor)
    end subroutine fortran_scale_scalar

    ! Array-returning Fortran function taking no_arg_check dummy
    function doubled_two(buf) result(res)
        real(c_float), intent(in) :: buf(*)
        !GCC$ attributes no_arg_check :: buf
        real(c_double) :: res(2)
        real(c_double) :: s
        s = sum_f64_arr(buf, 2_c_int32_t)
        res(1) = s
        res(2) = s * 2.0d0
    end function doubled_two

    ! Helper receiving assumed-shape array and forwarding to non-bind(C) no_arg_check
    subroutine forward_assumed_shape(a)
        real(c_double), intent(inout) :: a(:)
        call fortran_scale_arr(a, int(size(a), c_int32_t), 3.0d0)
        call fortran_scale_scalar(a, int(size(a), c_int32_t), 2.0d0)
    end subroutine forward_assumed_shape

end module directive_no_arg_check_01_mod

program directive_no_arg_check_01
    use iso_c_binding
    use directive_no_arg_check_01_mod
    implicit none

    real(c_float) :: f1(4), f2(2, 2), f3(2, 2, 2), f4(2, 2, 1, 2)
    real(c_double) :: d1(6), d2(2, 3), d_scalar
    real(c_double), allocatable :: da(:)
    integer(c_int32_t) :: i32(4)
    integer(c_int64_t) :: i64(2, 2)
    character(len=6) :: s
    character(len=3) :: carr(2)
    character(len=:), allocatable :: ds
    type(c_pair) :: p1, parr(2), pout
    real(c_double) :: r2(2)
    procedure(scale_f64_inout), pointer :: fp => null()
    integer :: i

    ! 1D-4D arrays of real(4), real(8), int32, int64
    f1 = [1.0, 2.0, 3.0, 4.0]
    f2 = reshape([1.0, 2.0, 3.0, 4.0], [2, 2])
    f3 = 1.5
    f4 = 2.0
    if (abs(sum_f32_arr(f1, 4_c_int32_t) - 10.0) > 1.0e-5) error stop 1
    if (abs(sum_f32_arr(f2, 4_c_int32_t) - 10.0) > 1.0e-5) error stop 2
    if (abs(sum_f32_arr(f3, 8_c_int32_t) - 12.0) > 1.0e-5) error stop 3
    if (abs(sum_f32_arr(f4, 8_c_int32_t) - 16.0) > 1.0e-5) error stop 4

    d1 = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0]
    d2 = reshape([1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0], [2, 3])
    if (abs(sum_f64_arr(d1, 6_c_int32_t) - 21.0d0) > 1.0d-12) error stop 5
    if (abs(sum_f64_arr(d2, 6_c_int32_t) - 21.0d0) > 1.0d-12) error stop 6
    if (abs(sum_f64_scalar(d2, 6_c_int32_t) - 21.0d0) > 1.0d-12) error stop 7

    i32 = [10, 20, 30, 40]
    i64 = reshape([100_c_int64_t, 200_c_int64_t, 300_c_int64_t, 400_c_int64_t], [2, 2])
    if (sum_i32_arr(i32, 4_c_int32_t) /= 100) error stop 8
    if (sum_i64_arr(i64, 4_c_int32_t) /= 1000_c_int64_t) error stop 9

    ! Scalar writeback & scalar passed to array dummy
    d_scalar = 7.5d0
    if (abs(sum_f64_arr(d_scalar, 1_c_int32_t) - 7.5d0) > 1.0d-12) error stop 10
    call scale_f64_unspec(d_scalar, 1_c_int32_t, 4.0d0)
    if (abs(d_scalar - 30.0d0) > 1.0d-12) error stop 11
    call scale_f64_scalar_inout(d_scalar, 1_c_int32_t, 0.5d0)
    if (abs(d_scalar - 15.0d0) > 1.0d-12) error stop 12

    ! Allocatable & assumed-shape to non-bind(C) array & scalar dummies
    allocate(da(6))
    da = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0]
    call forward_assumed_shape(da)
    !GCC$ unroll 2
    do i = 1, 6
        if (abs(da(i) - 6.0d0 * real(i, c_double)) > 1.0d-12) error stop 13
    end do

    ! Strided FixedSizeArray sections: Unspecified, intent(inout),
    ! passed to BOTH array and scalar dummies
    d1 = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0]
    call scale_f64_unspec(d1(1:6:2), 3_c_int32_t, 10.0d0)
    if (abs(d1(1) - 10.0d0) > 1.0d-12) error stop 14
    if (abs(d1(2) - 2.0d0) > 1.0d-12) error stop 14
    if (abs(d1(3) - 30.0d0) > 1.0d-12) error stop 14
    if (abs(d1(5) - 50.0d0) > 1.0d-12) error stop 14

    call scale_f64_inout(d1(2:6:2), 3_c_int32_t, 5.0d0)
    if (abs(d1(2) - 10.0d0) > 1.0d-12) error stop 15
    if (abs(d1(4) - 20.0d0) > 1.0d-12) error stop 15
    if (abs(d1(6) - 30.0d0) > 1.0d-12) error stop 15

    call fill_f64_out(d1(1:6:2), 3_c_int32_t, 100.0d0)
    if (abs(d1(1) - 101.0d0) > 1.0d-12) error stop 16
    if (abs(d1(3) - 102.0d0) > 1.0d-12) error stop 16
    if (abs(d1(5) - 103.0d0) > 1.0d-12) error stop 16

    call scale_f64_scalar_inout(d1(1:6:2), 3_c_int32_t, 2.0d0)
    if (abs(d1(1) - 202.0d0) > 1.0d-12) error stop 17
    if (abs(d1(3) - 204.0d0) > 1.0d-12) error stop 17
    if (abs(d1(5) - 206.0d0) > 1.0d-12) error stop 17

    call fill_f64_scalar_out(d1(2:6:2), 3_c_int32_t, 50.0d0)
    if (abs(d1(2) - 51.0d0) > 1.0d-12) error stop 18
    if (abs(d1(4) - 52.0d0) > 1.0d-12) error stop 18
    if (abs(d1(6) - 53.0d0) > 1.0d-12) error stop 18

    ! Strided Allocatable sections to BOTH array and scalar dummies
    da = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0]
    call scale_f64_unspec(da(1:6:2), 3_c_int32_t, 10.0d0)
    if (abs(da(1) - 10.0d0) > 1.0d-12) error stop 19
    if (abs(da(3) - 30.0d0) > 1.0d-12) error stop 19
    if (abs(da(5) - 50.0d0) > 1.0d-12) error stop 19
    call scale_f64_scalar_inout(da(2:6:2), 3_c_int32_t, 3.0d0)
    if (abs(da(2) - 6.0d0) > 1.0d-12) error stop 20
    if (abs(da(4) - 12.0d0) > 1.0d-12) error stop 20
    if (abs(da(6) - 18.0d0) > 1.0d-12) error stop 20
    call fill_f64_out(da(1:6:2), 3_c_int32_t, 70.0d0)
    if (abs(da(1) - 71.0d0) > 1.0d-12) error stop 21
    if (abs(da(3) - 72.0d0) > 1.0d-12) error stop 21
    if (abs(da(5) - 73.0d0) > 1.0d-12) error stop 21

    ! Character scalar, substring, array element, literal, deferred-length
    s = "ABCDEF"
    if (check_chars_arr(s, 6_c_int32_t) /= 65+66+67+68+69+70) error stop 22
    if (check_chars_scalar(s, 6_c_int32_t) /= 65+66+67+68+69+70) error stop 23
    if (check_chars_arr(s(2:4), 3_c_int32_t) /= 66+67+68) error stop 24
    if (check_chars_scalar(s(2:4), 3_c_int32_t) /= 66+67+68) error stop 25
    carr(1) = "ABC"
    carr(2) = "XYZ"
    if (check_chars_arr(carr(2), 3_c_int32_t) /= 88+89+90) error stop 26
    if (check_chars_scalar(carr(2), 3_c_int32_t) /= 88+89+90) error stop 27
    if (check_chars_arr("ABCD", 4_c_int32_t) /= 65+66+67+68) error stop 28
    if (check_chars_scalar("ABCD", 4_c_int32_t) /= 65+66+67+68) error stop 29
    ds = "HIJK"
    if (check_chars_arr(ds, 4_c_int32_t) /= 72+73+74+75) error stop 30
    if (check_chars_scalar(ds, 4_c_int32_t) /= 72+73+74+75) error stop 31
    call modify_chars_arr(ds, 4_c_int32_t)
    if (ds /= "IJKL") error stop 32

    ! bind(C) struct scalar & array + sret struct-returning function
    p1 = c_pair(3_c_int32_t, 4.5d0)
    parr(1) = c_pair(1_c_int32_t, 2.0d0)
    parr(2) = c_pair(5_c_int32_t, 6.0d0)
    if (abs(sum_c_pair(p1, 1_c_int32_t) - 7.5d0) > 1.0d-12) error stop 33
    if (abs(sum_c_pair(parr, 2_c_int32_t) - 14.0d0) > 1.0d-12) error stop 34
    pout = make_c_pair(p1)
    if (pout%a /= 13 .or. abs(pout%b - 9.0d0) > 1.0d-12) error stop 35

    ! ArrayItem sequence association d(2)
    d1 = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0]
    if (abs(sum_f64_arr(d1(2), 3_c_int32_t) - 9.0d0) > 1.0d-12) error stop 36
    call scale_f64_inout(d1(2), 3_c_int32_t, 2.0d0)
    if (abs(d1(1) - 1.0d0) > 1.0d-12) error stop 37
    if (abs(d1(2) - 4.0d0) > 1.0d-12) error stop 37
    if (abs(d1(3) - 6.0d0) > 1.0d-12) error stop 37
    if (abs(d1(4) - 8.0d0) > 1.0d-12) error stop 37
    if (abs(d1(5) - 5.0d0) > 1.0d-12) error stop 37

    ! Rvalue expressions
    if (abs(sum_f64_arr(15.0d0 + 25.0d0, 1_c_int32_t) - 40.0d0) > 1.0d-12) error stop 38
    if (abs(sum_f64_scalar(15.0d0 + 25.0d0, 1_c_int32_t) - 40.0d0) > 1.0d-12) error stop 39
    if (abs(sum_f64_arr([7.0d0, 8.0d0], 2_c_int32_t) - 15.0d0) > 1.0d-12) error stop 40

    ! Procedure pointer
    fp => scale_f64_inout
    d1 = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0]
    call fp(d1, 3_c_int32_t, 4.0d0)
    if (abs(d1(1) - 4.0d0) > 1.0d-12) error stop 41
    if (abs(d1(3) - 12.0d0) > 1.0d-12) error stop 41

    ! Array-returning function
    r2 = doubled_two([3.0d0, 5.0d0])
    if (abs(r2(1) - 8.0d0) > 1.0d-12) error stop 42
    if (abs(r2(2) - 16.0d0) > 1.0d-12) error stop 42

    print *, "ok"
end program directive_no_arg_check_01
