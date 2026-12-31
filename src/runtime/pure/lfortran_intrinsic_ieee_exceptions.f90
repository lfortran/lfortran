module lfortran_intrinsic_ieee_exceptions
    implicit none

    type ieee_flag_type
        integer :: value
    end type

    type(ieee_flag_type), parameter :: ieee_invalid = ieee_flag_type(1)
    type(ieee_flag_type), parameter :: ieee_overflow = ieee_flag_type(2)
    type(ieee_flag_type), parameter :: ieee_divide_by_zero = ieee_flag_type(3)
    type(ieee_flag_type), parameter :: ieee_underflow = ieee_flag_type(4)
    type(ieee_flag_type), parameter :: ieee_inexact = ieee_flag_type(5)

    type(ieee_flag_type), parameter :: ieee_usual(3) = &
        [ieee_overflow, ieee_divide_by_zero, ieee_invalid]
    type(ieee_flag_type), parameter :: ieee_all(5) = &
        [ieee_usual, ieee_underflow, ieee_inexact]

    ! IEEE status type (for saving/restoring floating-point status)
    type ieee_status_type
        private
        integer(4) :: flags(5)
        integer(4) :: rounding
        integer(4) :: halting(5)
    end type

    ! IEEE modes type (for saving/restoring floating-point modes)
    type ieee_modes_type
        private
        integer(4) :: rounding
        integer(4) :: halting(5)
    end type

    ! In IEEE_SUPPORT_FLAG, X is optional only in the single precision
    ! specific, which also answers a reference without X: two specifics
    ! whose only real argument is optional would not be distinguishable
    ! (F2018 C1514).
    interface ieee_support_flag
        module procedure spieee_support_flag, dpieee_support_flag, &
            qpieee_support_flag, xpieee_support_flag
    end interface

contains

    elemental subroutine ieee_get_flag(flag, flag_value)
        type(ieee_flag_type), intent(in) :: flag
        logical, intent(out) :: flag_value
        interface
            pure integer(4) function c_ieee_get_flag(flag_val) &
                    bind(c, name="_lfortran_ieee_get_flag")
                integer(4), value, intent(in) :: flag_val
            end function
        end interface
        flag_value = (c_ieee_get_flag(flag%value) /= 0)
    end subroutine

    elemental subroutine ieee_set_flag(flag, flag_value)
        type(ieee_flag_type), intent(in) :: flag
        logical, intent(in) :: flag_value
        interface
            pure subroutine c_ieee_set_flag(flag_val, val) &
                    bind(c, name="_lfortran_ieee_set_flag")
                integer(4), value, intent(in) :: flag_val, val
            end subroutine
        end interface
        integer(4) :: v
        if (flag_value) then
            v = 1
        else
            v = 0
        end if
        call c_ieee_set_flag(flag%value, v)
    end subroutine

    elemental subroutine ieee_get_halting_mode(flag, halting)
        type(ieee_flag_type), intent(in) :: flag
        logical, intent(out) :: halting
        interface
            pure integer(4) function c_ieee_get_halting_mode(flag_val) &
                    bind(c, name="_lfortran_ieee_get_halting_mode")
                integer(4), value, intent(in) :: flag_val
            end function
        end interface
        halting = (c_ieee_get_halting_mode(flag%value) /= 0)
    end subroutine

    elemental subroutine ieee_set_halting_mode(flag, halting)
        type(ieee_flag_type), intent(in) :: flag
        logical, intent(in) :: halting
        interface
            pure subroutine c_ieee_set_halting_mode(flag_val, halting_val) &
                    bind(c, name="_lfortran_ieee_set_halting_mode")
                integer(4), value, intent(in) :: flag_val, halting_val
            end subroutine
        end interface
        integer(4) :: h
        if (halting) then
            h = 1
        else
            h = 0
        end if
        call c_ieee_set_halting_mode(flag%value, h)
    end subroutine

    subroutine ieee_get_status(status_value)
        type(ieee_status_type), intent(out) :: status_value
        interface
            integer(4) function c_ieee_get_rounding_mode() &
                    bind(c, name="_lfortran_ieee_get_rounding_mode")
            end function
            pure integer(4) function c_ieee_get_flag(flag_val) &
                    bind(c, name="_lfortran_ieee_get_flag")
                integer(4), value, intent(in) :: flag_val
            end function
            pure integer(4) function c_ieee_get_halting_mode(flag_val) &
                    bind(c, name="_lfortran_ieee_get_halting_mode")
                integer(4), value, intent(in) :: flag_val
            end function
        end interface
        integer(4) :: i
        status_value%rounding = c_ieee_get_rounding_mode()
        do i = 1, 5
            status_value%flags(i) = c_ieee_get_flag(i)
            status_value%halting(i) = c_ieee_get_halting_mode(i)
        end do
    end subroutine

    subroutine ieee_set_status(status_value)
        type(ieee_status_type), intent(in) :: status_value
        interface
            subroutine c_ieee_set_rounding_mode(mode) &
                    bind(c, name="_lfortran_ieee_set_rounding_mode")
                integer(4), value, intent(in) :: mode
            end subroutine
            pure subroutine c_ieee_set_flag(flag_val, val) &
                    bind(c, name="_lfortran_ieee_set_flag")
                integer(4), value, intent(in) :: flag_val, val
            end subroutine
            pure subroutine c_ieee_set_halting_mode(flag_val, halting_val) &
                    bind(c, name="_lfortran_ieee_set_halting_mode")
                integer(4), value, intent(in) :: flag_val, halting_val
            end subroutine
            pure integer(4) function c_ieee_support_halting(flag_val) &
                    bind(c, name="_lfortran_ieee_support_halting")
                integer(4), value, intent(in) :: flag_val
            end function
        end interface
        integer(4) :: i
        ! Disable halting first so restoring raised flags never traps with SIGFPE
        do i = 1, 5
            if (c_ieee_support_halting(i) /= 0) then
                call c_ieee_set_halting_mode(i, 0)
            end if
        end do
        call c_ieee_set_rounding_mode(status_value%rounding)
        ! Raise saved-true flags first, then clear saved-false flags so side-effect
        ! flags (e.g. inexact from overflow/underflow) cannot remain spuriously set
        do i = 1, 5
            if (status_value%flags(i) /= 0) then
                call c_ieee_set_flag(i, 1)
            end if
        end do
        do i = 1, 5
            if (status_value%flags(i) == 0) then
                call c_ieee_set_flag(i, 0)
            end if
        end do
        ! Finally restore the saved halting modes
        do i = 1, 5
            if (c_ieee_support_halting(i) /= 0) then
                call c_ieee_set_halting_mode(i, status_value%halting(i))
            end if
        end do
    end subroutine

    subroutine ieee_get_modes(modes)
        type(ieee_modes_type), intent(out) :: modes
        interface
            integer(4) function c_ieee_get_rounding_mode() &
                    bind(c, name="_lfortran_ieee_get_rounding_mode")
            end function
            pure integer(4) function c_ieee_get_halting_mode(flag_val) &
                    bind(c, name="_lfortran_ieee_get_halting_mode")
                integer(4), value, intent(in) :: flag_val
            end function
        end interface
        integer(4) :: i
        modes%rounding = c_ieee_get_rounding_mode()
        do i = 1, 5
            modes%halting(i) = c_ieee_get_halting_mode(i)
        end do
    end subroutine

    subroutine ieee_set_modes(modes)
        type(ieee_modes_type), intent(in) :: modes
        interface
            subroutine c_ieee_set_rounding_mode(mode) &
                    bind(c, name="_lfortran_ieee_set_rounding_mode")
                integer(4), value, intent(in) :: mode
            end subroutine
            pure subroutine c_ieee_set_halting_mode(flag_val, halting_val) &
                    bind(c, name="_lfortran_ieee_set_halting_mode")
                integer(4), value, intent(in) :: flag_val, halting_val
            end subroutine
            pure integer(4) function c_ieee_support_halting(flag_val) &
                    bind(c, name="_lfortran_ieee_support_halting")
                integer(4), value, intent(in) :: flag_val
            end function
        end interface
        integer(4) :: i
        call c_ieee_set_rounding_mode(modes%rounding)
        do i = 1, 5
            if (c_ieee_support_halting(i) /= 0) then
                call c_ieee_set_halting_mode(i, modes%halting(i))
            end if
        end do
    end subroutine

    pure function spieee_support_flag(flag, x) result(r)
        type(ieee_flag_type), intent(in) :: flag
        real(4), intent(in), optional :: x
        logical :: r
        interface
            pure integer(4) function c_ieee_support_flag(flag_val) &
                    bind(c, name="_lfortran_ieee_support_flag")
                integer(4), value, intent(in) :: flag_val
            end function
        end interface
        r = (c_ieee_support_flag(flag%value) /= 0)
    end function

    pure function dpieee_support_flag(flag, x) result(r)
        type(ieee_flag_type), intent(in) :: flag
        real(8), intent(in) :: x
        logical :: r
        interface
            pure integer(4) function c_ieee_support_flag(flag_val) &
                    bind(c, name="_lfortran_ieee_support_flag")
                integer(4), value, intent(in) :: flag_val
            end function
        end interface
        r = (c_ieee_support_flag(flag%value) /= 0)
    end function

    pure function xpieee_support_flag(flag, x) result(r)
        type(ieee_flag_type), intent(in) :: flag
        real(10), intent(in) :: x
        logical :: r
        interface
            pure integer(4) function c_ieee_support_flag(flag_val) &
                    bind(c, name="_lfortran_ieee_support_flag")
                integer(4), value, intent(in) :: flag_val
            end function
        end interface
        r = (c_ieee_support_flag(flag%value) /= 0)
    end function

    pure function qpieee_support_flag(flag, x) result(r)
        type(ieee_flag_type), intent(in) :: flag
        real(16), intent(in) :: x
        logical :: r
        interface
            pure integer(4) function c_ieee_support_flag(flag_val) &
                    bind(c, name="_lfortran_ieee_support_flag")
                integer(4), value, intent(in) :: flag_val
            end function
        end interface
        r = (c_ieee_support_flag(flag%value) /= 0)
    end function

    pure function ieee_support_halting(flag) result(r)
        type(ieee_flag_type), intent(in) :: flag
        logical :: r
        interface
            pure integer(4) function c_ieee_support_halting(flag_val) &
                    bind(c, name="_lfortran_ieee_support_halting")
                integer(4), value, intent(in) :: flag_val
            end function
        end interface
        r = (c_ieee_support_halting(flag%value) /= 0)
    end function

end module
