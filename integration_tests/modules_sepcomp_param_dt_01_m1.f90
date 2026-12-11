module modules_sepcomp_param_dt_01_m1
    implicit none
    private

    type, public :: one_t
        real :: x
    end type one_t

    type(one_t), public, parameter :: ONE_PARAM = one_t(x=1.0)
end module modules_sepcomp_param_dt_01_m1
