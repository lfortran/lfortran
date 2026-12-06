module mod_argmemonly_01_mod
    use iso_fortran_env, only: dp => real64
    implicit none
    integer :: mod_state = 0
    real(dp), parameter :: scale_factor = 2.5_dp
    real(dp) :: mod_bias = 1.25_dp
contains
    subroutine set_state(v)
        integer, intent(in) :: v
        mod_state = v
    end subroutine set_state

    integer function get_state() result(res)
        res = mod_state
    end function get_state

    real(dp) function leaf_math(x, y) result(res)
        real(dp), intent(in) :: x, y
        res = scale_factor * x + y
    end function leaf_math

    pure real(dp) function pure_with_mod_read(x) result(res)
        real(dp), intent(in) :: x
        res = x + mod_bias
    end function pure_with_mod_read
end module mod_argmemonly_01_mod
