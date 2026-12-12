module modules_sepcomp_param_dt_01_m2
    implicit none
    private

    public :: two_sub1, two_sub2

contains
    subroutine two_sub1(r)
        real, intent(out) :: r
        r = 2.0
    end subroutine two_sub1

    subroutine two_sub2(r)
        use modules_sepcomp_param_dt_01_m1, only: one_t, ONE_PARAM
        real, intent(out) :: r
        type(one_t), parameter :: TWO_PARAM(*) = [ONE_PARAM]
        r = TWO_PARAM(1)%x
    end subroutine two_sub2
end module modules_sepcomp_param_dt_01_m2
