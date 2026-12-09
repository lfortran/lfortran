module mod_avail_ext_inline_01_mod
    use iso_fortran_env, only: dp => real64
    implicit none
    private

    real(dp), public :: a_coeff = 2.5_dp
    real(dp), public :: b_coeff = -1.2_dp
    real(dp) :: priv_scale = 3.0_dp
    real(dp), parameter :: priv_offset = 2.0_dp

    public :: rate_helper, arrhenius_rate, isnan_wrapper, my_is_nan, uses_private_var, uses_private_fn

    interface my_is_nan
        module procedure priv_isnan_dble
    end interface

contains

    real(dp) function rate_helper(x) result(res)
        real(dp), intent(in) :: x
        res = exp(x) + priv_offset
    end function rate_helper

    real(dp) function arrhenius_rate(temp) result(res)
        real(dp), intent(in) :: temp
        res = a_coeff * rate_helper(b_coeff / temp)
    end function arrhenius_rate

    logical function isnan_wrapper(x) result(res)
        real(dp), intent(in) :: x
        res = isnan(x)
    end function isnan_wrapper

    logical function priv_isnan_dble(x) result(res)
        real(dp), intent(in) :: x
        res = isnan(x)
    end function priv_isnan_dble

    real(dp) function priv_helper(x) result(res)
        real(dp), intent(in) :: x
        res = 2.0_dp * x + 1.0_dp
    end function priv_helper

    real(dp) function uses_private_var(x) result(res)
        real(dp), intent(in) :: x
        res = priv_scale * x
    end function uses_private_var

    real(dp) function uses_private_fn(x) result(res)
        real(dp), intent(in) :: x
        res = priv_helper(x)
    end function uses_private_fn

end module mod_avail_ext_inline_01_mod
