module lfortran_intrinsic_ieee_arithmetic
    use ieee_exceptions
    implicit none

    type ieee_class_type
        integer :: value
    end type

    ! IEEE class constants - initialize with distinct values
    type(ieee_class_type), parameter :: ieee_signaling_nan = ieee_class_type(1)
    type(ieee_class_type), parameter :: ieee_quiet_nan = ieee_class_type(2)
    type(ieee_class_type), parameter :: ieee_negative_inf = ieee_class_type(3)
    type(ieee_class_type), parameter :: ieee_negative_normal = ieee_class_type(4)
    type(ieee_class_type), parameter :: ieee_negative_denormal = ieee_class_type(5)
    type(ieee_class_type), parameter :: ieee_negative_zero = ieee_class_type(6)
    type(ieee_class_type), parameter :: ieee_positive_zero = ieee_class_type(7)
    type(ieee_class_type), parameter :: ieee_positive_denormal = ieee_class_type(8)
    type(ieee_class_type), parameter :: ieee_positive_normal = ieee_class_type(9)
    type(ieee_class_type), parameter :: ieee_positive_inf = ieee_class_type(10)

    type ieee_round_type
        integer :: value
    end type

    ! IEEE rounding mode constants
    type(ieee_round_type), parameter :: ieee_nearest = ieee_round_type(0)
    type(ieee_round_type), parameter :: ieee_to_zero = ieee_round_type(1)
    type(ieee_round_type), parameter :: ieee_up = ieee_round_type(2)
    type(ieee_round_type), parameter :: ieee_down = ieee_round_type(3)
    type(ieee_round_type), parameter :: ieee_other = ieee_round_type(4)

    interface ieee_class
        module procedure spieee_class, dpieee_class, qpieee_class, xpieee_class
    end interface

    interface operator(==)
        module procedure ieee_class_type_eq, ieee_round_type_eq
    end interface

    interface operator(/=)
        module procedure ieee_class_type_ne, ieee_round_type_ne
    end interface

    interface ieee_value
        module procedure spieee_value, dpieee_value, qpieee_value, xpieee_value
    end interface

    interface ieee_is_nan
        module procedure spieee_is_nan, dpieee_is_nan, qpieee_is_nan, xpieee_is_nan
    end interface

    interface ieee_is_finite
        module procedure spieee_is_finite, dpieee_is_finite, qpieee_is_finite, xpieee_is_finite
    end interface

    interface ieee_is_negative
        module procedure spieee_is_negative, dpieee_is_negative, qpieee_is_negative, xpieee_is_negative
    end interface

    interface ieee_copy_sign
        module procedure spieee_copy_sign, dpieee_copy_sign, qpieee_copy_sign, xpieee_copy_sign
    end interface

    interface ieee_support_datatype
        module procedure spieee_support_datatype, dpieee_support_datatype, qpieee_support_datatype, xpieee_support_datatype
    end interface
    
    interface ieee_is_normal
        module procedure spieee_is_normal, dpieee_is_normal, qpieee_is_normal, xpieee_is_normal
    end interface

    interface ieee_unordered
        module procedure spieee_unordered, dpieee_unordered
    end interface

    interface ieee_logb
        module procedure spieee_logb, dpieee_logb
    end interface
    
    interface ieee_rem
        module procedure spieee_rem, dpieee_rem
    end interface

    interface ieee_fma
        module procedure spieee_fma, dpieee_fma, qpieee_fma, xpieee_fma
    end interface

    interface ieee_support_inf
        module procedure spieee_support_inf, dpieee_support_inf, qpieee_support_inf, xpieee_support_inf
    end interface

    interface ieee_support_nan
        module procedure spieee_support_nan, dpieee_support_nan, qpieee_support_nan, xpieee_support_nan
    end interface

    ! New functions for complete IEEE support
    interface ieee_next_after
        module procedure spieee_next_after, dpieee_next_after, &
            qpieee_next_after, xpieee_next_after, &
            spieee_next_after_dp, spieee_next_after_xp, spieee_next_after_qp, &
            dpieee_next_after_sp, dpieee_next_after_xp, dpieee_next_after_qp, &
            xpieee_next_after_sp, xpieee_next_after_dp, xpieee_next_after_qp, &
            qpieee_next_after_sp, qpieee_next_after_dp, qpieee_next_after_xp
    end interface

    interface ieee_next_down
        module procedure spieee_next_down, dpieee_next_down
    end interface

    interface ieee_next_up
        module procedure spieee_next_up, dpieee_next_up
    end interface

    interface ieee_rint
        module procedure spieee_rint, dpieee_rint
    end interface

    interface ieee_scalb
        module procedure spieee_scalb, dpieee_scalb
    end interface

    interface ieee_int
        module procedure spieee_int, dpieee_int
    end interface

    interface ieee_real
        module procedure spieee_real_i32, dpieee_real_i32
        module procedure spieee_real_i64, dpieee_real_i64
    end interface

    ! In the IEEE_SUPPORT_* inquiries below, X is optional only in the
    ! single precision specific, which also answers a reference without X:
    ! two specifics whose only real argument is optional would not be
    ! distinguishable (F2018 C1514).
    interface ieee_support_denormal
        module procedure spieee_support_denormal, dpieee_support_denormal, qpieee_support_denormal, xpieee_support_denormal
    end interface

    interface ieee_support_divide
        module procedure spieee_support_divide, dpieee_support_divide, qpieee_support_divide, xpieee_support_divide
    end interface

    interface ieee_support_sqrt
        module procedure spieee_support_sqrt, dpieee_support_sqrt, qpieee_support_sqrt, xpieee_support_sqrt
    end interface

    interface ieee_support_standard
        module procedure spieee_support_standard, dpieee_support_standard, qpieee_support_standard, xpieee_support_standard
    end interface

    interface ieee_support_io
        module procedure spieee_support_io, dpieee_support_io, qpieee_support_io, xpieee_support_io
    end interface

    interface ieee_support_rounding
        module procedure spieee_support_rounding, dpieee_support_rounding, qpieee_support_rounding, xpieee_support_rounding
    end interface

    interface
        pure integer function ieee_selected_real_kind(p, r, radix)
            integer, intent(in), optional :: p, r, radix
        end function
    end interface

    contains

    elemental function ieee_class_type_eq(lhs, rhs) result(r)
        type(ieee_class_type), intent(in) :: lhs, rhs
        logical :: r
        r = lhs%value == rhs%value
    end function

    elemental function ieee_class_type_ne(lhs, rhs) result(r)
        type(ieee_class_type), intent(in) :: lhs, rhs
        logical :: r
        r = lhs%value /= rhs%value
    end function

    elemental function ieee_round_type_eq(lhs, rhs) result(r)
        type(ieee_round_type), intent(in) :: lhs, rhs
        logical :: r
        r = lhs%value == rhs%value
    end function

    elemental function ieee_round_type_ne(lhs, rhs) result(r)
        type(ieee_round_type), intent(in) :: lhs, rhs
        logical :: r
        r = lhs%value /= rhs%value
    end function

    elemental function spieee_class(x) result(y)
        use iso_fortran_env, only: real32
        real(real32), intent(in) :: x
        type(ieee_class_type) :: y
        integer(4) :: bits, expo, frac
        bits = transfer(x, 0_4)
        expo = iand(ishft(bits, -23), int(z'FF', kind=4))
        frac = iand(bits, int(z'007FFFFF', kind=4))
        if (expo == int(z'FF', kind=4)) then
            if (frac == 0) then
                if (bits < 0) then
                    y = ieee_negative_inf
                else
                    y = ieee_positive_inf
                end if
            else if (iand(frac, int(z'00400000', kind=4)) /= 0) then
                y = ieee_quiet_nan
            else
                y = ieee_signaling_nan
            end if
        else if (expo == 0) then
            if (frac == 0) then
                if (bits < 0) then
                    y = ieee_negative_zero
                else
                    y = ieee_positive_zero
                end if
            else
                if (bits < 0) then
                    y = ieee_negative_denormal
                else
                    y = ieee_positive_denormal
                end if
            end if
        else
            if (bits < 0) then
                y = ieee_negative_normal
            else
                y = ieee_positive_normal
            end if
        end if
    end function

    elemental function dpieee_class(x) result(y)
        use iso_fortran_env, only: real64, int64
        real(real64), intent(in) :: x
        type(ieee_class_type) :: y
        integer(int64) :: bits, expo, frac
        bits = transfer(x, 0_int64)
        expo = iand(ishft(bits, -52), int(z'7FF', kind=8))
        frac = iand(bits, int(z'000FFFFFFFFFFFFF', kind=8))
        if (expo == int(z'7FF', kind=8)) then
            if (frac == 0_int64) then
                if (bits < 0_int64) then
                    y = ieee_negative_inf
                else
                    y = ieee_positive_inf
                end if
            else if (iand(frac, int(z'0008000000000000', kind=8)) /= 0_int64) then
                y = ieee_quiet_nan
            else
                y = ieee_signaling_nan
            end if
        else if (expo == 0_int64) then
            if (frac == 0_int64) then
                if (bits < 0_int64) then
                    y = ieee_negative_zero
                else
                    y = ieee_positive_zero
                end if
            else
                if (bits < 0_int64) then
                    y = ieee_negative_denormal
                else
                    y = ieee_positive_denormal
                end if
            end if
        else
            if (bits < 0_int64) then
                y = ieee_negative_normal
            else
                y = ieee_positive_normal
            end if
        end if
    end function

    elemental function spieee_value(x, cls) result(y)
        use iso_fortran_env, only: real32
        real(real32), intent(in) :: x
        type(ieee_class_type), intent(in) :: cls
        real(real32) :: y
        ! Generate special IEEE values based on class type
        select case (cls%value)
        case (1)  ! ieee_signaling_nan
            y = transfer(int(z'7FA00000', kind=4), 1.0_real32)
        case (2)  ! ieee_quiet_nan
            y = transfer(int(z'7FC00000', kind=4), 1.0_real32)
        case (3)  ! ieee_negative_inf
            y = transfer(int(z'FF800000', kind=4), 1.0_real32)
        case (4)  ! ieee_negative_normal
            y = -1.0_real32
        case (5)  ! ieee_negative_denormal
            y = transfer(int(z'80000001', kind=4), 1.0_real32)
        case (6)  ! ieee_negative_zero
            y = transfer(int(z'80000000', kind=4), 1.0_real32)
        case (7)  ! ieee_positive_zero
            y = 0.0_real32
        case (8)  ! ieee_positive_denormal
            y = transfer(int(z'00000001', kind=4), 1.0_real32)
        case (9)  ! ieee_positive_normal
            y = 1.0_real32
        case (10)  ! ieee_positive_inf
            y = transfer(int(z'7F800000', kind=4), 1.0_real32)
        case (11)  ! ieee_other_value
            y = x
        case default
            y = x
        end select
    end function

    elemental function dpieee_value(x, cls) result(y)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        type(ieee_class_type), intent(in) :: cls
        real(real64) :: y
        ! Generate special IEEE values based on class type
        select case (cls%value)
        case (1)  ! ieee_signaling_nan
            y = transfer(int(z'7FF4000000000000', kind=8), 1.0_real64)
        case (2)  ! ieee_quiet_nan
            y = transfer(int(z'7FF8000000000000', kind=8), 1.0_real64)
        case (3)  ! ieee_negative_inf
            y = transfer(int(z'FFF0000000000000', kind=8), 1.0_real64)
        case (4)  ! ieee_negative_normal
            y = -1.0_real64
        case (5)  ! ieee_negative_denormal
            y = transfer(int(z'8000000000000001', kind=8), 1.0_real64)
        case (6)  ! ieee_negative_zero
            y = transfer(int(z'8000000000000000', kind=8), 1.0_real64)
        case (7)  ! ieee_positive_zero
            y = 0.0_real64
        case (8)  ! ieee_positive_denormal
            y = transfer(int(z'0000000000000001', kind=8), 1.0_real64)
        case (9)  ! ieee_positive_normal
            y = 1.0_real64
        case (10)  ! ieee_positive_inf
            y = transfer(int(z'7FF0000000000000', kind=8), 1.0_real64)
        case (11)  ! ieee_other_value
            y = x
        case default
            y = x
        end select
    end function

    elemental function spieee_is_nan(x) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in) :: x
        logical :: r
        r = isnan(x)
    end function

    elemental function dpieee_is_nan(x) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        logical :: r
        r = isnan(x)
    end function

    elemental function spieee_is_finite(x) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in) :: x
        logical :: r
        r = x == x .and. .not. (x /= x .or. abs(x) > huge(x))
    end function

    elemental function dpieee_is_finite(x) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        logical :: r
        r = x == x .and. .not. (x /= x .or. abs(x) > huge(x))
    end function

    elemental function spieee_is_negative(x) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in) :: x
        logical :: r
        ! Check if x is negative: includes -0.0
        ! Use sign() to check the sign bit: sign(1.0, x) returns 1.0 or -1.0 based on sign of x
        r = sign(1.0_real32, x) < 0.0_real32
    end function

    elemental function dpieee_is_negative(x) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        logical :: r
        ! Check if x is negative: includes -0.0
        ! Use sign() to check the sign bit: sign(1.0, x) returns 1.0 or -1.0 based on sign of x
        r = sign(1.0_real64, x) < 0.0_real64
    end function

    elemental function spieee_copy_sign(x, y) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in) :: x, y
        real(real32) :: r
        r = abs(x) * sign(1.0_real32, y)
    end function

    elemental function dpieee_copy_sign(x, y) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x, y
        real(real64) :: r
        r = abs(x) * sign(1.0_real64, y)
    end function

    pure function spieee_support_datatype(x) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in), optional :: x
        logical :: r
        r = .true.
    end function

    pure function dpieee_support_datatype(x) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        logical :: r
        r = .true.
    end function

    elemental function spieee_is_normal(x) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in) :: x
        logical :: r
        r = x == 0.0_real32 .or. (abs(x) >= tiny(x) .and. abs(x) <= huge(x))
    end function

    elemental function dpieee_is_normal(x) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        logical :: r
        r = x == 0.0_real64 .or. (abs(x) >= tiny(x) .and. abs(x) <= huge(x))
    end function

    elemental function spieee_unordered(x, y) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in) :: x, y
        logical :: r
        r = x /= x .or. y /= y
    end function

    elemental function dpieee_unordered(x, y) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x, y
        logical :: r
        r = x /= x .or. y /= y
    end function

    elemental function spieee_logb(x) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in) :: x
        real(real32) :: r
        interface
            pure real(real32) function c_logbf(x) bind(c, name="logbf")
                import :: real32
                real(real32), intent(in), value :: x
            end function
        end interface
        r = c_logbf(x)
    end function

    elemental function dpieee_logb(x) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        real(real64) :: r
        interface
            pure real(real64) function c_logb(x) bind(c, name="logb")
                import :: real64
                real(real64), intent(in), value :: x
            end function
        end interface
        r = c_logb(x)
    end function

    elemental function spieee_rem(x, y) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in) :: x, y
        real(real32) :: r
        interface
            pure real(real32) function c_remainderf(x, y) bind(c, name="remainderf")
                import :: real32
                real(real32), intent(in), value :: x, y
            end function
        end interface
        r = c_remainderf(x, y)
    end function

    elemental function dpieee_rem(x, y) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x, y
        real(real64) :: r
        interface
            pure real(real64) function c_remainder(x, y) bind(c, name="remainder")
                import :: real64
                real(real64), intent(in), value :: x, y
            end function
        end interface
        r = c_remainder(x, y)
    end function

    elemental function spieee_fma(a, b, c) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in) :: a, b, c
        real(real32) :: r
        interface
            pure real(real32) function c_fmaf(a, b, c) bind(c, name="fmaf")
                import :: real32
                real(real32), intent(in), value :: a, b, c
            end function
        end interface
        r = c_fmaf(a, b, c)
    end function

    elemental function dpieee_fma(a, b, c) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: a, b, c
        real(real64) :: r
        interface
            pure real(real64) function c_fma(a, b, c) bind(c, name="fma")
                import :: real64
                real(real64), intent(in), value :: a, b, c
            end function
        end interface
        r = c_fma(a, b, c)
    end function

    pure function spieee_support_inf(x) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in), optional :: x
        logical :: r
        r = .true.
    end function

    pure function dpieee_support_inf(x) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        logical :: r
        r = .true.
    end function

    pure function spieee_support_nan(x) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in), optional :: x
        logical :: r
        r = .true.
    end function

    pure function dpieee_support_nan(x) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        logical :: r
        r = .true.
    end function

    ! ========================================================================
    ! New IEEE Arithmetic Functions
    ! ========================================================================

    ! IEEE_NEXT_AFTER: Next representable value in direction of y
    elemental function spieee_next_after(x, y) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in) :: x, y
        real(real32) :: r
        interface
            pure real(real32) function c_nextafterf(x, y) bind(c, name="nextafterf")
                import :: real32
                real(real32), intent(in), value :: x, y
            end function
        end interface
        r = c_nextafterf(x, y)
    end function

    elemental function dpieee_next_after(x, y) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x, y
        real(real64) :: r
        interface
            pure real(real64) function c_nextafter(x, y) bind(c, name="nextafter")
                import :: real64
                real(real64), intent(in), value :: x, y
            end function
        end interface
        r = c_nextafter(x, y)
    end function

    elemental function spieee_next_after_dp(x, y) result(r)
        use iso_fortran_env, only: real32, real64
        real(real32), intent(in) :: x
        real(real64), intent(in) :: y
        real(real32) :: r, dir
        real(real64) :: xw
        interface
            pure real(real32) function c_nextafterf(x, y) bind(c, name="nextafterf")
                import :: real32
                real(real32), intent(in), value :: x, y
            end function
        end interface
        if (x /= x) then
            r = x
        else if (y /= y) then
            r = real(y, kind=real32)
        else
            xw = real(x, kind=real64)
            if (xw == y) then
                r = x
            else if (xw < y) then
                dir = transfer(int(z'7F800000', kind=4), 1.0_real32)
                r = c_nextafterf(x, dir)
            else
                dir = transfer(int(z'FF800000', kind=4), 1.0_real32)
                r = c_nextafterf(x, dir)
            end if
        end if
    end function

    elemental function dpieee_next_after_sp(x, y) result(r)
        use iso_fortran_env, only: real32, real64
        real(real64), intent(in) :: x
        real(real32), intent(in) :: y
        real(real64) :: r
        interface
            pure real(real64) function c_nextafter(x, y) bind(c, name="nextafter")
                import :: real64
                real(real64), intent(in), value :: x, y
            end function
        end interface
        r = c_nextafter(x, real(y, kind=real64))
    end function

    ! IEEE_NEXT_DOWN: Next representable value toward negative infinity
    elemental function spieee_next_down(x) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in) :: x
        real(real32) :: r
        real(real32) :: neg_inf
        interface
            pure real(real32) function c_nextafterf(x, y) bind(c, name="nextafterf")
                import :: real32
                real(real32), intent(in), value :: x, y
            end function
        end interface
        ! Generate negative infinity: -1.0 / 0.0
        neg_inf = -1.0_real32 / 0.0_real32
        r = c_nextafterf(x, neg_inf)
    end function

    elemental function dpieee_next_down(x) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        real(real64) :: r
        real(real64) :: neg_inf
        interface
            pure real(real64) function c_nextafter(x, y) bind(c, name="nextafter")
                import :: real64
                real(real64), intent(in), value :: x, y
            end function
        end interface
        ! Generate negative infinity: -1.0 / 0.0
        neg_inf = -1.0_real64 / 0.0_real64
        r = c_nextafter(x, neg_inf)
    end function

    ! IEEE_NEXT_UP: Next representable value toward positive infinity
    elemental function spieee_next_up(x) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in) :: x
        real(real32) :: r
        real(real32) :: pos_inf
        interface
            pure real(real32) function c_nextafterf(x, y) bind(c, name="nextafterf")
                import :: real32
                real(real32), intent(in), value :: x, y
            end function
        end interface
        ! Generate positive infinity: 1.0 / 0.0
        pos_inf = 1.0_real32 / 0.0_real32
        r = c_nextafterf(x, pos_inf)
    end function

    elemental function dpieee_next_up(x) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        real(real64) :: r
        real(real64) :: pos_inf
        interface
            pure real(real64) function c_nextafter(x, y) bind(c, name="nextafter")
                import :: real64
                real(real64), intent(in), value :: x, y
            end function
        end interface
        ! Generate positive infinity: 1.0 / 0.0
        pos_inf = 1.0_real64 / 0.0_real64
        r = c_nextafter(x, pos_inf)
    end function

    ! IEEE_RINT: Round to nearest integer using current rounding mode
    elemental function spieee_rint(x) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in) :: x
        real(real32) :: r
        ! TODO: Implement with rounding mode support
        ! For now, use round to nearest even (default)
        interface
        pure real(real32) function c_rintf(x) bind(c, name="rintf")
            import :: real32
            real(real32), intent(in), value :: x
            end function
        end interface
        r = c_rintf(x)
    end function

    elemental function dpieee_rint(x) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        real(real64) :: r
        ! TODO: Implement with rounding mode support
        interface
        pure real(real64) function c_rint(x) bind(c, name="rint")
            import :: real64
            real(real64), intent(in), value :: x
            end function
        end interface
        r = c_rint(x)
    end function

    ! IEEE_SCALB: Scale by power of radix (x * 2^i)
    elemental function spieee_scalb(x, i) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in) :: x
        integer, intent(in) :: i
        real(real32) :: r
        interface
        pure real(real32) function c_scalbnf(x, n) bind(c, name="scalbnf")
            import :: real32
            real(real32), intent(in), value :: x
            integer, intent(in), value :: n
            end function
        end interface
        r = c_scalbnf(x, i)
    end function

    elemental function dpieee_scalb(x, i) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        integer, intent(in) :: i
        real(real64) :: r
        interface
        pure real(real64) function c_scalbn(x, n) bind(c, name="scalbn")
            import :: real64
            real(real64), intent(in), value :: x
            integer, intent(in), value :: n
            end function
        end interface
        r = c_scalbn(x, i)
    end function

    ! IEEE_INT: Convert real to integer (Fortran 2018)
    elemental function spieee_int(x) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in) :: x
        integer :: r
        ! TODO: Accept round parameter for rounding mode
        r = nint(x)
    end function

    elemental function dpieee_int(x) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        integer :: r
        ! TODO: Accept round parameter for rounding mode
        r = nint(x)
    end function

    ! IEEE_REAL: Convert integer to real (Fortran 2018)
    elemental function spieee_real_i32(x, y) result(r)
        use iso_fortran_env, only: real32
        integer, intent(in) :: x
        real(real32), intent(in) :: y  ! for kind only
        real(real32) :: r
        r = real(x, kind=real32)
    end function

    elemental function dpieee_real_i32(x, y) result(r)
        use iso_fortran_env, only: real64
        integer, intent(in) :: x
        real(real64), intent(in) :: y  ! for kind only
        real(real64) :: r
        r = real(x, kind=real64)
    end function

    elemental function spieee_real_i64(x, y) result(r)
        use iso_fortran_env, only: real32, int64
        integer(int64), intent(in) :: x
        real(real32), intent(in) :: y  ! for kind only
        real(real32) :: r
        r = real(x, kind=real32)
    end function

    elemental function dpieee_real_i64(x, y) result(r)
        use iso_fortran_env, only: real64, int64
        integer(int64), intent(in) :: x
        real(real64), intent(in) :: y  ! for kind only
        real(real64) :: r
        r = real(x, kind=real64)
    end function

    ! ========================================================================
    ! IEEE Support Inquiry Functions
    ! ========================================================================

    ! IEEE_SUPPORT_DENORMAL
    pure function spieee_support_denormal(x) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in), optional :: x
        logical :: r
        ! Most modern hardware supports denormals
        r = .true.
    end function

    pure function dpieee_support_denormal(x) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        logical :: r
        r = .true.
    end function

    ! IEEE_SUPPORT_DIVIDE
    pure function spieee_support_divide(x) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in), optional :: x
        logical :: r
        r = .true.
    end function

    pure function dpieee_support_divide(x) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        logical :: r
        r = .true.
    end function

    ! IEEE_SUPPORT_SQRT
    pure function spieee_support_sqrt(x) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in), optional :: x
        logical :: r
        r = .true.
    end function

    pure function dpieee_support_sqrt(x) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        logical :: r
        r = .true.
    end function

    ! IEEE_SUPPORT_STANDARD
    pure function spieee_support_standard(x) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in), optional :: x
        logical :: r
        ! Return true if full IEEE 754 standard is supported
        r = .true.
    end function

    pure function dpieee_support_standard(x) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        logical :: r
        r = .true.
    end function

    ! IEEE_SUPPORT_IO
    pure function spieee_support_io(x) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in), optional :: x
        logical :: r
        ! Formatted I/O of IEEE values (Inf, NaN)
        r = .true.
    end function

    pure function dpieee_support_io(x) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        logical :: r
        r = .true.
    end function

    ! IEEE_SUPPORT_ROUNDING
    pure function spieee_support_rounding(round_value, x) result(r)
        use iso_fortran_env, only: real32
        type(ieee_round_type), intent(in) :: round_value
        real(real32), intent(in), optional :: x
        logical :: r
        interface
            pure integer(4) function c_ieee_support_rounding(mode) &
                    bind(c, name="_lfortran_ieee_support_rounding")
                integer(4), value, intent(in) :: mode
            end function
        end interface
        r = (c_ieee_support_rounding(round_value%value) /= 0)
    end function

    pure function dpieee_support_rounding(round_value, x) result(r)
        use iso_fortran_env, only: real64
        type(ieee_round_type), intent(in) :: round_value
        real(real64), intent(in) :: x
        logical :: r
        interface
            pure integer(4) function c_ieee_support_rounding(mode) &
                    bind(c, name="_lfortran_ieee_support_rounding")
                integer(4), value, intent(in) :: mode
            end function
        end interface
        r = (c_ieee_support_rounding(round_value%value) /= 0)
    end function

    ! ========================================================================
    ! Rounding Mode Functions (Subroutines)
    ! ========================================================================

    ! IEEE_GET_ROUNDING_MODE
    subroutine ieee_get_rounding_mode(round_value)
        type(ieee_round_type), intent(out) :: round_value
        interface
            integer(4) function c_ieee_get_rounding_mode() &
                    bind(c, name="_lfortran_ieee_get_rounding_mode")
            end function
        end interface
        round_value = ieee_round_type(c_ieee_get_rounding_mode())
    end subroutine

    ! IEEE_SET_ROUNDING_MODE
    subroutine ieee_set_rounding_mode(round_value)
        type(ieee_round_type), intent(in) :: round_value
        interface
            subroutine c_ieee_set_rounding_mode(mode) &
                    bind(c, name="_lfortran_ieee_set_rounding_mode")
                integer(4), value, intent(in) :: mode
            end subroutine
        end interface
        call c_ieee_set_rounding_mode(round_value%value)
    end subroutine

    ! ========================================================================
    ! Exception Handling Functions (Subroutines)
    ! ========================================================================

    ! IEEE_GET_UNDERFLOW_MODE
    subroutine ieee_get_underflow_mode(gradual)
        logical, intent(out) :: gradual
        ! TODO: Implement using C binding to query FTZ/DAZ mode
        gradual = .true.
    end subroutine

    ! IEEE_SET_UNDERFLOW_MODE
    subroutine ieee_set_underflow_mode(gradual)
        logical, intent(in) :: gradual
        ! TODO: Implement using C binding to set FTZ/DAZ mode
    end subroutine

    ! real(10) is stored as x87 80-bit extended precision, IEEE binary128 or
    ! binary64 depending on the target, so the real(10) specifics do not
    ! rely on tiny(), huge() or the bits of a particular format, except that
    ! all three are little-endian with the smallest denormal value encoded as
    ! 1 in the low 64 bits. Its infinity and quiet NaN are converted from the
    ! real(8) ones. The bits of a real(10) value are read from an array of two,
    ! so that at least 16 bytes are read when real(10) is binary64.
    !
    ! The specifics call no procedure that uses real(10), and they are not
    ! called by other procedures: unused procedures are removed in a fixed
    ! number of rounds, which would keep the real(10) callees of unused
    ! procedures. Every program that uses this module would then contain
    ! real(10) code, which not every target can compile.
    elemental function xpieee_value(x, cls) result(y)
        real(10), intent(in) :: x
        type(ieee_class_type), intent(in) :: cls
        real(10) :: y
        real(8) :: d
        integer(8) :: inf_bits(2), quiet_bit(2)
        select case (cls%value)
        case (1)  ! ieee_signaling_nan
            ! The infinity with the fraction bit below the quiet bit set.
            ! The quiet bit is the one bit in which the quiet NaN and the
            ! infinity differ, taken from the first word that has it (the
            ! bytes past the storage of real(10) are not used).
            d = transfer(int(z'7FF0000000000000', kind=8), d)
            y = d
            inf_bits = transfer([y, 0.0_10], inf_bits, 2)
            d = transfer(int(z'7FF8000000000000', kind=8), d)
            y = d
            quiet_bit = ieor(transfer([y, 0.0_10], quiet_bit, 2), inf_bits)
            if (quiet_bit(1) /= 0_8) quiet_bit(2) = 0_8
            inf_bits(1) = ior(inf_bits(1), ishft(quiet_bit(1), -1))
            inf_bits(2) = ior(inf_bits(2), ishft(quiet_bit(2), -1))
            y = transfer(inf_bits, y)
        case (2, 3, 4, 6, 7, 9, 10)
            ! The real(8) infinities, quiet NaN, zeros and +-1 convert exactly
            d = dpieee_value(0.0_8, cls)
            y = d
        case (5)  ! ieee_negative_denormal
            y = -transfer([1_8, 0_8], y)
        case (8)  ! ieee_positive_denormal
            y = transfer([1_8, 0_8], y)
        case (11)  ! ieee_other_value
            y = x
        case default
            y = x
        end select
    end function

    elemental function xpieee_class(x) result(y)
        real(10), intent(in) :: x
        type(ieee_class_type) :: y
        real(8) :: d
        real(10) :: inf, qnan, dmin, nmin
        integer(8) :: bits(2), inf_bits(2), quiet_bit(2)
        integer :: i
        logical :: negative, denormal
        negative = sign(1.0_10, x) < 0.0_10
        d = transfer(int(z'7FF0000000000000', kind=8), d)
        inf = d
        if (x /= x) then
            ! The quiet bit, as in xpieee_value
            d = transfer(int(z'7FF8000000000000', kind=8), d)
            qnan = d
            inf_bits = transfer([inf, 0.0_10], inf_bits, 2)
            quiet_bit = ieor(transfer([qnan, 0.0_10], quiet_bit, 2), inf_bits)
            if (quiet_bit(1) /= 0_8) quiet_bit(2) = 0_8
            bits = transfer([x, 0.0_10], bits, 2)
            if (iand(bits(1), quiet_bit(1)) /= 0_8 .or. &
                    iand(bits(2), quiet_bit(2)) /= 0_8) then
                y = ieee_quiet_nan
            else
                y = ieee_signaling_nan
            end if
        else if (abs(x) == inf) then
            if (negative) then
                y = ieee_negative_inf
            else
                y = ieee_positive_inf
            end if
        else if (x == 0.0_10) then
            if (negative) then
                y = ieee_negative_zero
            else
                y = ieee_positive_zero
            end if
        else
            ! Use tiny(0.0_8) = 2^-1022 as the fast-path guard rather than
            ! tiny(x): 2^-1022 is exact in binary64, x87 80-bit and binary128,
            ! is never below the smallest normal value N on any of the three
            ! formats (#17203), and avoids baking a host-specific tiny(real(10))
            ! (2^-16382 on x87/binary128 hosts) into the .mod file, which would
            ! underflow to 0.0_10 when loaded on a binary64-long-double host.
            ! Below N, and up to 2*N, adjacent values are the smallest denormal
            ! dmin apart; from 2*N they are 2*dmin apart, so 2*N is the smallest
            ! power of two to which adding dmin is rounded away. That takes at
            ! most 113 doublings.
            denormal = .false.
            if (abs(x) < real(tiny(0.0_8), kind=10)) then
                dmin = transfer([1_8, 0_8], dmin)
                nmin = dmin
                do i = 1, 128
                    if (nmin + dmin == nmin) exit
                    nmin = 2 * nmin
                end do
                denormal = abs(x) < nmin / 2
            end if
            if (denormal .and. negative) then
                y = ieee_negative_denormal
            else if (denormal) then
                y = ieee_positive_denormal
            else if (negative) then
                y = ieee_negative_normal
            else
                y = ieee_positive_normal
            end if
        end if
    end function

    ! Normal or zero, as classified by xpieee_class
    elemental function xpieee_is_normal(x) result(r)
        real(10), intent(in) :: x
        logical :: r
        real(8) :: d
        real(10) :: inf, dmin, nmin
        integer :: i
        d = transfer(int(z'7FF0000000000000', kind=8), d)
        inf = d
        if (x /= x .or. abs(x) == inf) then
            r = .false.
        else if (x == 0.0_10 .or. .not. (abs(x) < real(tiny(0.0_8), kind=10))) then
            r = .true.
        else
            dmin = transfer([1_8, 0_8], dmin)
            nmin = dmin
            do i = 1, 128
                if (nmin + dmin == nmin) exit
                nmin = 2 * nmin
            end do
            r = .not. (abs(x) < nmin / 2)
        end if
    end function

    elemental function xpieee_is_nan(x) result(r)
        real(10), intent(in) :: x
        logical :: r
        r = x /= x
    end function

    elemental function xpieee_is_finite(x) result(r)
        real(10), intent(in) :: x
        logical :: r
        real(8) :: d
        real(10) :: inf
        d = transfer(int(z'7FF0000000000000', kind=8), d)
        inf = d
        r = x == x .and. abs(x) /= inf
    end function

    elemental function xpieee_is_negative(x) result(r)
        real(10), intent(in) :: x
        logical :: r
        r = sign(1.0_10, x) < 0.0_10
    end function

    elemental function xpieee_copy_sign(x, y) result(r)
        real(10), intent(in) :: x, y
        real(10) :: r
        r = abs(x) * sign(1.0_10, y)
    end function

    elemental function xpieee_fma(a, b, c) result(r)
        real(10), intent(in) :: a, b, c
        real(10) :: r
        interface
            pure subroutine c_ieee_fma10(a, b, c, r) bind(c, name="_lfortran_ieee_fma10")
                real(10), intent(in) :: a, b, c
                real(10), intent(out) :: r
            end subroutine
        end interface
        call c_ieee_fma10(a, b, c, r)
    end function

    elemental function xpieee_next_after(x, y) result(r)
        real(10), intent(in) :: x, y
        real(10) :: r
        interface
            pure subroutine c_ieee_next_after10(x, y, r) bind(c, name="_lfortran_ieee_next_after10")
                real(10), intent(in) :: x, y
                real(10), intent(out) :: r
            end subroutine
        end interface
        call c_ieee_next_after10(x, y, r)
    end function

    elemental function spieee_next_after_xp(x, y) result(r)
        use iso_fortran_env, only: real32
        real(real32), intent(in) :: x
        real(10), intent(in) :: y
        real(real32) :: r, dir
        real(10) :: xw
        interface
            pure real(real32) function c_nextafterf(x, y) bind(c, name="nextafterf")
                import :: real32
                real(real32), intent(in), value :: x, y
            end function
        end interface
        if (x /= x) then
            r = x
        else if (y /= y) then
            r = real(y, kind=real32)
        else
            xw = real(x, kind=10)
            if (xw == y) then
                r = x
            else if (xw < y) then
                dir = transfer(int(z'7F800000', kind=4), 1.0_real32)
                r = c_nextafterf(x, dir)
            else
                dir = transfer(int(z'FF800000', kind=4), 1.0_real32)
                r = c_nextafterf(x, dir)
            end if
        end if
    end function

    elemental function dpieee_next_after_xp(x, y) result(r)
        use iso_fortran_env, only: real64
        real(real64), intent(in) :: x
        real(10), intent(in) :: y
        real(real64) :: r, dir
        real(10) :: xw
        interface
            pure real(real64) function c_nextafter(x, y) bind(c, name="nextafter")
                import :: real64
                real(real64), intent(in), value :: x, y
            end function
        end interface
        if (x /= x) then
            r = x
        else if (y /= y) then
            r = real(y, kind=real64)
        else
            xw = real(x, kind=10)
            if (xw == y) then
                r = x
            else if (xw < y) then
                dir = transfer(int(z'7FF0000000000000', kind=8), 1.0_real64)
                r = c_nextafter(x, dir)
            else
                dir = transfer(int(z'FFF0000000000000', kind=8), 1.0_real64)
                r = c_nextafter(x, dir)
            end if
        end if
    end function

    elemental function xpieee_next_after_sp(x, y) result(r)
        use iso_fortran_env, only: real32
        real(10), intent(in) :: x
        real(real32), intent(in) :: y
        real(10) :: r, yw
        interface
            pure subroutine c_ieee_next_after10(x, y, r) bind(c, name="_lfortran_ieee_next_after10")
                real(10), intent(in) :: x, y
                real(10), intent(out) :: r
            end subroutine
        end interface
        yw = real(y, kind=10)
        call c_ieee_next_after10(x, yw, r)
    end function

    elemental function xpieee_next_after_dp(x, y) result(r)
        use iso_fortran_env, only: real64
        real(10), intent(in) :: x
        real(real64), intent(in) :: y
        real(10) :: r, yw
        interface
            pure subroutine c_ieee_next_after10(x, y, r) bind(c, name="_lfortran_ieee_next_after10")
                real(10), intent(in) :: x, y
                real(10), intent(out) :: r
            end subroutine
        end interface
        yw = real(y, kind=10)
        call c_ieee_next_after10(x, yw, r)
    end function

    elemental function xpieee_next_after_qp(x, y) result(r)
        use iso_fortran_env, only: real64, real128
        real(10), intent(in) :: x
        real(real128), intent(in) :: y
        real(10) :: r, dir
        real(real64) :: d
        real(real128) :: xw
        interface
            pure subroutine c_ieee_next_after10(x, y, r) bind(c, name="_lfortran_ieee_next_after10")
                real(10), intent(in) :: x, y
                real(10), intent(out) :: r
            end subroutine
        end interface
        if (x /= x) then
            r = x
        else if (y /= y) then
            r = real(y, kind=10)
        else
            xw = real(x, kind=real128)
            if (xw == y) then
                r = x
            else if (xw < y) then
                d = transfer(int(z'7FF0000000000000', kind=8), 1.0_real64)
                dir = real(d, kind=10)
                call c_ieee_next_after10(x, dir, r)
            else
                d = transfer(int(z'FFF0000000000000', kind=8), 1.0_real64)
                dir = real(d, kind=10)
                call c_ieee_next_after10(x, dir, r)
            end if
        end if
    end function

    elemental function qpieee_next_after_xp(x, y) result(r)
        use iso_fortran_env, only: real128
        real(real128), intent(in) :: x
        real(10), intent(in) :: y
        real(real128) :: r, yw
        interface
            pure subroutine c_ieee_next_afterq(x, y, r) bind(c, name="_lfortran_ieee_next_afterq")
                import :: real128
                real(real128), intent(in) :: x, y
                real(real128), intent(out) :: r
            end subroutine
        end interface
        yw = real(y, kind=real128)
        call c_ieee_next_afterq(x, yw, r)
    end function

    pure function xpieee_support_datatype(x) result(r)
        real(10), intent(in) :: x
        logical :: r
        r = .true.
    end function

    pure function xpieee_support_inf(x) result(r)
        real(10), intent(in) :: x
        logical :: r
        r = .true.
    end function

    pure function xpieee_support_nan(x) result(r)
        real(10), intent(in) :: x
        logical :: r
        r = .true.
    end function

    pure function xpieee_support_denormal(x) result(r)
        real(10), intent(in) :: x
        logical :: r
        r = .true.
    end function

    pure function xpieee_support_divide(x) result(r)
        real(10), intent(in) :: x
        logical :: r
        r = .true.
    end function

    pure function xpieee_support_sqrt(x) result(r)
        real(10), intent(in) :: x
        logical :: r
        r = .true.
    end function

    pure function xpieee_support_standard(x) result(r)
        real(10), intent(in) :: x
        logical :: r
        r = .true.
    end function

    pure function xpieee_support_io(x) result(r)
        real(10), intent(in) :: x
        logical :: r
        r = .true.
    end function

    pure function xpieee_support_rounding(round_value, x) result(r)
        type(ieee_round_type), intent(in) :: round_value
        real(10), intent(in) :: x
        logical :: r
        interface
            pure integer(4) function c_ieee_support_rounding(mode) &
                    bind(c, name="_lfortran_ieee_support_rounding")
                integer(4), value, intent(in) :: mode
            end function
        end interface
        r = (c_ieee_support_rounding(round_value%value) /= 0)
    end function

    elemental function qpieee_value(x, cls) result(y)
        use iso_fortran_env, only: real128
        real(real128), intent(in) :: x
        type(ieee_class_type), intent(in) :: cls
        real(real128) :: y
        ! The low 64 bits of each special value come first, then the high 64.
        select case (cls%value)
        case (1)  ! ieee_signaling_nan
            y = transfer([0_8, int(z'7FFF400000000000', kind=8)], 1.0_real128)
        case (2)  ! ieee_quiet_nan
            y = transfer([0_8, int(z'7FFF800000000000', kind=8)], 1.0_real128)
        case (3)  ! ieee_negative_inf
            y = transfer([0_8, int(z'FFFF000000000000', kind=8)], 1.0_real128)
        case (4)  ! ieee_negative_normal
            y = -1.0_real128
        case (5)  ! ieee_negative_denormal
            y = transfer([1_8, int(z'8000000000000000', kind=8)], 1.0_real128)
        case (6)  ! ieee_negative_zero
            y = transfer([0_8, int(z'8000000000000000', kind=8)], 1.0_real128)
        case (7)  ! ieee_positive_zero
            y = 0.0_real128
        case (8)  ! ieee_positive_denormal
            y = transfer([1_8, 0_8], 1.0_real128)
        case (9)  ! ieee_positive_normal
            y = 1.0_real128
        case (10)  ! ieee_positive_inf
            y = transfer([0_8, int(z'7FFF000000000000', kind=8)], 1.0_real128)
        case (11)  ! ieee_other_value
            y = x
        case default
            y = x
        end select
    end function

    elemental function qpieee_class(x) result(y)
        use iso_fortran_env, only: real128, int64
        real(real128), intent(in) :: x
        type(ieee_class_type) :: y
        ! The low 64 bits of the fraction come first, then the sign, the
        ! 15-bit exponent and the high 48 bits of the fraction.
        integer(int64) :: bits(2), expo, frac_hi
        bits = transfer(x, bits)
        expo = iand(ishft(bits(2), -48), int(z'7FFF', kind=8))
        frac_hi = iand(bits(2), int(z'0000FFFFFFFFFFFF', kind=8))
        if (expo == int(z'7FFF', kind=8)) then
            if (frac_hi == 0_int64 .and. bits(1) == 0_int64) then
                if (bits(2) < 0_int64) then
                    y = ieee_negative_inf
                else
                    y = ieee_positive_inf
                end if
            else if (iand(frac_hi, int(z'0000800000000000', kind=8)) /= 0_int64) then
                y = ieee_quiet_nan
            else
                y = ieee_signaling_nan
            end if
        else if (expo == 0_int64) then
            if (frac_hi == 0_int64 .and. bits(1) == 0_int64) then
                if (bits(2) < 0_int64) then
                    y = ieee_negative_zero
                else
                    y = ieee_positive_zero
                end if
            else
                if (bits(2) < 0_int64) then
                    y = ieee_negative_denormal
                else
                    y = ieee_positive_denormal
                end if
            end if
        else
            if (bits(2) < 0_int64) then
                y = ieee_negative_normal
            else
                y = ieee_positive_normal
            end if
        end if
    end function

    elemental function qpieee_is_normal(x) result(r)
        use iso_fortran_env, only: real128
        real(real128), intent(in) :: x
        logical :: r
        r = x == 0.0_real128 .or. (abs(x) >= tiny(x) .and. abs(x) <= huge(x))
    end function

    elemental function qpieee_is_nan(x) result(r)
        use iso_fortran_env, only: real128
        real(real128), intent(in) :: x
        logical :: r
        r = x /= x
    end function

    elemental function qpieee_is_finite(x) result(r)
        use iso_fortran_env, only: real128
        real(real128), intent(in) :: x
        logical :: r
        r = x == x .and. .not. (abs(x) > huge(x))
    end function

    elemental function qpieee_is_negative(x) result(r)
        use iso_fortran_env, only: real128
        real(real128), intent(in) :: x
        logical :: r
        r = sign(1.0_real128, x) < 0.0_real128
    end function

    elemental function qpieee_copy_sign(x, y) result(r)
        use iso_fortran_env, only: real128
        real(real128), intent(in) :: x, y
        real(real128) :: r
        r = abs(x) * sign(1.0_real128, y)
    end function

    elemental function qpieee_fma(a, b, c) result(r)
        use iso_fortran_env, only: real128
        real(real128), intent(in) :: a, b, c
        real(real128) :: r
        interface
            pure subroutine c_ieee_fmaq(a, b, c, r) bind(c, name="_lfortran_ieee_fmaq")
                import :: real128
                real(real128), intent(in) :: a, b, c
                real(real128), intent(out) :: r
            end subroutine
        end interface
        call c_ieee_fmaq(a, b, c, r)
    end function

    elemental function qpieee_next_after(x, y) result(r)
        use iso_fortran_env, only: real128
        real(real128), intent(in) :: x, y
        real(real128) :: r
        interface
            pure subroutine c_ieee_next_afterq(x, y, r) bind(c, name="_lfortran_ieee_next_afterq")
                import :: real128
                real(real128), intent(in) :: x, y
                real(real128), intent(out) :: r
            end subroutine
        end interface
        call c_ieee_next_afterq(x, y, r)
    end function

    elemental function spieee_next_after_qp(x, y) result(r)
        use iso_fortran_env, only: real32, real128
        real(real32), intent(in) :: x
        real(real128), intent(in) :: y
        real(real32) :: r, dir
        real(real128) :: xw
        interface
            pure real(real32) function c_nextafterf(x, y) bind(c, name="nextafterf")
                import :: real32
                real(real32), intent(in), value :: x, y
            end function
        end interface
        if (x /= x) then
            r = x
        else if (y /= y) then
            r = real(y, kind=real32)
        else
            xw = real(x, kind=real128)
            if (xw == y) then
                r = x
            else if (xw < y) then
                dir = transfer(int(z'7F800000', kind=4), 1.0_real32)
                r = c_nextafterf(x, dir)
            else
                dir = transfer(int(z'FF800000', kind=4), 1.0_real32)
                r = c_nextafterf(x, dir)
            end if
        end if
    end function

    elemental function dpieee_next_after_qp(x, y) result(r)
        use iso_fortran_env, only: real64, real128
        real(real64), intent(in) :: x
        real(real128), intent(in) :: y
        real(real64) :: r, dir
        real(real128) :: xw
        interface
            pure real(real64) function c_nextafter(x, y) bind(c, name="nextafter")
                import :: real64
                real(real64), intent(in), value :: x, y
            end function
        end interface
        if (x /= x) then
            r = x
        else if (y /= y) then
            r = real(y, kind=real64)
        else
            xw = real(x, kind=real128)
            if (xw == y) then
                r = x
            else if (xw < y) then
                dir = transfer(int(z'7FF0000000000000', kind=8), 1.0_real64)
                r = c_nextafter(x, dir)
            else
                dir = transfer(int(z'FFF0000000000000', kind=8), 1.0_real64)
                r = c_nextafter(x, dir)
            end if
        end if
    end function

    elemental function qpieee_next_after_sp(x, y) result(r)
        use iso_fortran_env, only: real32, real128
        real(real128), intent(in) :: x
        real(real32), intent(in) :: y
        real(real128) :: r, yw
        interface
            pure subroutine c_ieee_next_afterq(x, y, r) bind(c, name="_lfortran_ieee_next_afterq")
                import :: real128
                real(real128), intent(in) :: x, y
                real(real128), intent(out) :: r
            end subroutine
        end interface
        yw = real(y, kind=real128)
        call c_ieee_next_afterq(x, yw, r)
    end function

    elemental function qpieee_next_after_dp(x, y) result(r)
        use iso_fortran_env, only: real64, real128
        real(real128), intent(in) :: x
        real(real64), intent(in) :: y
        real(real128) :: r, yw
        interface
            pure subroutine c_ieee_next_afterq(x, y, r) bind(c, name="_lfortran_ieee_next_afterq")
                import :: real128
                real(real128), intent(in) :: x, y
                real(real128), intent(out) :: r
            end subroutine
        end interface
        yw = real(y, kind=real128)
        call c_ieee_next_afterq(x, yw, r)
    end function

    pure function qpieee_support_datatype(x) result(r)
        use iso_fortran_env, only: real128
        real(real128), intent(in) :: x
        logical :: r
        r = .true.
    end function

    pure function qpieee_support_inf(x) result(r)
        use iso_fortran_env, only: real128
        real(real128), intent(in) :: x
        logical :: r
        r = .true.
    end function

    pure function qpieee_support_nan(x) result(r)
        use iso_fortran_env, only: real128
        real(real128), intent(in) :: x
        logical :: r
        r = .true.
    end function

    pure function qpieee_support_denormal(x) result(r)
        use iso_fortran_env, only: real128
        real(real128), intent(in) :: x
        logical :: r
        r = .true.
    end function

    pure function qpieee_support_divide(x) result(r)
        use iso_fortran_env, only: real128
        real(real128), intent(in) :: x
        logical :: r
        r = .true.
    end function

    pure function qpieee_support_sqrt(x) result(r)
        use iso_fortran_env, only: real128
        real(real128), intent(in) :: x
        logical :: r
        r = .true.
    end function

    pure function qpieee_support_standard(x) result(r)
        use iso_fortran_env, only: real128
        real(real128), intent(in) :: x
        logical :: r
        r = .true.
    end function

    pure function qpieee_support_io(x) result(r)
        use iso_fortran_env, only: real128
        real(real128), intent(in) :: x
        logical :: r
        r = .true.
    end function

    pure function qpieee_support_rounding(round_value, x) result(r)
        use iso_fortran_env, only: real128
        type(ieee_round_type), intent(in) :: round_value
        real(real128), intent(in) :: x
        logical :: r
        interface
            pure integer(4) function c_ieee_support_rounding(mode) &
                    bind(c, name="_lfortran_ieee_support_rounding")
                integer(4), value, intent(in) :: mode
            end function
        end interface
        r = (c_ieee_support_rounding(round_value%value) /= 0)
    end function

end module
