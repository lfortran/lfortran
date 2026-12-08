! A module with a module-variable array bound (synthesizing a
! `__lcompilers_get_*` helper) defined in the same file as a global procedure
! (#17288).
module external_46_m
    implicit none
    integer :: nx = 3
contains
    function scale_arr(cs) result(res)
        real, dimension(nx), intent(in) :: cs
        real, dimension(nx) :: res
        res = cs * 2.0
    end function
end module

subroutine external_46_gproc(k)
    integer, intent(out) :: k
    k = 7
end subroutine
