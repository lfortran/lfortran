module modules_108_m2
    implicit none
    type :: modules_108_m1
        integer :: val = 0
    end type
contains
    subroutine run(x)
        use modules_108_m1, only: h => helper
        integer, intent(out) :: x
        call h(x)
    end subroutine

    subroutine set_val(f, x)
        type(modules_108_m1), intent(inout) :: f
        integer, intent(in) :: x
        f%val = x
    end subroutine
end module
