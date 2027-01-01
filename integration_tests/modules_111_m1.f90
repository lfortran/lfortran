module modules_111_m1
    implicit none
    type :: dim_t
        integer :: n = 2
    end type dim_t
    type :: sys_t
        integer :: n = 2
        type(dim_t) :: d
    end type sys_t
    abstract interface
        subroutine kernel(sys, x)
            import :: sys_t
            type(sys_t), intent(in) :: sys
            real(8), intent(inout) :: x(sys%n)
        end subroutine kernel
        subroutine nested_kernel(sys, x)
            import :: sys_t
            type(sys_t), intent(in) :: sys
            real(8), intent(inout) :: x(sys%d%n)
        end subroutine nested_kernel
    end interface
end module modules_111_m1
