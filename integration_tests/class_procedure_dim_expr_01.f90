module class_procedure_dim_expr_01_mod
    implicit none

    type :: base_t
        integer :: n = 3
    contains
        procedure, pass(self) :: rank => get_rank
    end type

    type, extends(base_t) :: child_t
    contains
        procedure, pass(self) :: work_before
        procedure, pass(self) :: work_after
    end type

contains

    subroutine work_before(self, s1, s2, lb_val, ub_val)
        class(child_t), intent(in) :: self
        integer, intent(out) :: s1, s2, lb_val, ub_val
        integer :: a(self%rank()), b(self%rank() - 1)
        integer :: c(self%rank() - 2 : self%rank() + 1)
        a = 1
        b = 2
        c = 3
        s1 = size(a)
        s2 = size(b)
        lb_val = lbound(c, 1)
        ub_val = ubound(c, 1)
    end subroutine work_before

    pure integer function get_rank(self)
        class(base_t), intent(in) :: self
        get_rank = self%n
    end function get_rank

    subroutine work_after(self, s1, s2, lb_val, ub_val)
        class(child_t), intent(in) :: self
        integer, intent(out) :: s1, s2, lb_val, ub_val
        integer :: shp(self%rank()), outshp(self%rank() - 1)
        integer :: shifted(self%rank() - 1 : 2 * self%rank())
        shp = 10
        outshp = 20
        shifted = 30
        s1 = size(shp)
        s2 = size(outshp)
        lb_val = lbound(shifted, 1)
        ub_val = ubound(shifted, 1)
    end subroutine work_after

end module class_procedure_dim_expr_01_mod

program class_procedure_dim_expr_01
    use class_procedure_dim_expr_01_mod
    implicit none
    type(child_t) :: c
    integer :: s1, s2, lb_val, ub_val

    call c%work_before(s1, s2, lb_val, ub_val)
    print *, s1, s2, lb_val, ub_val
    if (s1 /= 3) error stop
    if (s2 /= 2) error stop
    if (lb_val /= 1) error stop
    if (ub_val /= 4) error stop

    c%n = 4
    call c%work_after(s1, s2, lb_val, ub_val)
    print *, s1, s2, lb_val, ub_val
    if (s1 /= 4) error stop
    if (s2 /= 3) error stop
    if (lb_val /= 3) error stop
    if (ub_val /= 8) error stop
end program class_procedure_dim_expr_01
