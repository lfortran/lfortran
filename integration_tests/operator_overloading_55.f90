module op_ovl_54_m1
    implicit none
    type :: pt_t
        real :: x, y
    end type pt_t
    interface assignment(=)
        module procedure copy_pt
    end interface
    public :: pt_t, assignment(=)
    private :: copy_pt
contains
    subroutine copy_pt(dst, src)
        type(pt_t), intent(out) :: dst
        type(pt_t), intent(in) :: src
        dst%x = src%x * 2.0
        dst%y = src%y * 2.0
    end subroutine copy_pt
end module op_ovl_54_m1

module op_ovl_54_m2
    use op_ovl_54_m1, only: pt_t, assignment(=)
    implicit none
contains
    subroutine run_copy(a, b)
        type(pt_t), intent(out) :: a
        type(pt_t), intent(in) :: b
        a = b
    end subroutine run_copy
end module op_ovl_54_m2

program operator_overloading_54
    use op_ovl_54_m1, only: pt_t
    use op_ovl_54_m2, only: run_copy
    implicit none
    type(pt_t) :: a, b
    b%x = 3.0
    b%y = 4.0
    call run_copy(a, b)
    print *, a%x, a%y
    if (abs(a%x - 6.0) > 1.0e-6 .or. abs(a%y - 8.0) > 1.0e-6) error stop
end program operator_overloading_54
