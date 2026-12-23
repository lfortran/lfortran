module modules_111_m2
    use modules_111_m1, only: sys_t
    implicit none
contains
    subroutine double_it(sys, x)
        type(sys_t), intent(in) :: sys
        real(8), intent(inout) :: x(sys%n)
        x = 2.0d0 * x
    end subroutine double_it

    subroutine triple_it(sys, x)
        type(sys_t), intent(in) :: sys
        real(8), intent(inout) :: x(sys%d%n)
        x = 3.0d0 * x
    end subroutine triple_it
end module modules_111_m2
