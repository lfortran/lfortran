submodule (mangle_underscore_12_m) s1
    implicit none
    integer :: step = 3
    interface
        module integer function sub2(k)
            integer, intent(in) :: k
        end function
    end interface
contains
    subroutine helper(k)
        integer, intent(inout) :: k
        k = k + step
    end subroutine

    module subroutine sepm(k)
        integer, intent(inout) :: k
        call helper(k)
        k = k + 1
    end subroutine

    module integer function sepf(k)
        integer, intent(in) :: k
        sepf = sub2(k) + step
    end function
end submodule
