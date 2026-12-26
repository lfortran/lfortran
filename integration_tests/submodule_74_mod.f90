module submodule_74_mod
    implicit none
    integer :: base_val = 40
    interface
        module integer function geta()
        end function
        module subroutine bump(delta)
            integer, intent(in) :: delta
        end subroutine
    end interface
end module

submodule (submodule_74_mod) submodule_74_sub
    implicit none
contains
    module integer function geta()
        geta = base_val
    end function

    module subroutine bump(delta)
        integer, intent(in) :: delta
        base_val = base_val + delta
    end subroutine
end submodule
