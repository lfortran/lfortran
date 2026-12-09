module separate_compilation_81a_mod
    implicit none
contains
    subroutine slater_spin(rho, ex)
        real(8), intent(in) :: rho
        real(8), intent(out) :: ex
        real(8), parameter :: third = 1.0d0 / 3.0d0
        ex = rho ** third
    end subroutine slater_spin

    integer function add_param(x) result(r)
        integer, intent(in) :: x
        integer, parameter :: offset = 10
        r = x + offset
    end function add_param

    real(8) function scale_param(x) result(r)
        real(8), intent(in) :: x
        real(8), parameter :: factor = 2.5d0
        r = x * factor
    end function scale_param

    real(4) function scale_r4(x) result(r)
        real(4), intent(in) :: x
        real(4), parameter :: half = 0.5e0
        r = x * half
    end function scale_r4

    logical function xor_param(flag) result(r)
        logical, intent(in) :: flag
        logical, parameter :: invert = .true.
        r = flag .neqv. invert
    end function xor_param

    elemental real(8) function elem_pow_third(x) result(r)
        real(8), intent(in) :: x
        real(8), parameter :: third = 1.0d0 / 3.0d0
        r = x ** third
    end function elem_pow_third

    real(8) function derived_param(x) result(r)
        real(8), intent(in) :: x
        real(8), parameter :: pi = 4.0d0 * atan(1.0d0)
        real(8), parameter :: pi34 = 0.75d0 / pi
        r = x * pi34
    end function derived_param
end module separate_compilation_81a_mod
