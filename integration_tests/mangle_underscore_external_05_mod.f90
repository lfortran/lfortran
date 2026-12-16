module mangle_underscore_external_05_mod
    implicit none
    public :: mue05_sub, mue05_fn
    interface mue05_sub
        subroutine mue05_sub(k, opt)
            integer, intent(inout) :: k
            logical, optional, intent(in) :: opt
        end subroutine
        subroutine mue05_sub_r(x)
            real, intent(inout) :: x
        end subroutine
    end interface
    interface mue05_fn
        integer function mue05_fn(k)
            integer, intent(in) :: k
        end function
    end interface
end module
