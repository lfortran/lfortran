module mangle_underscore_12_m
    implicit none
    interface
        module subroutine sepm(k)
            integer, intent(inout) :: k
        end subroutine
        module integer function sepf(k)
            integer, intent(in) :: k
        end function
    end interface
contains
    subroutine call_from_mod(k)
        integer, intent(inout) :: k
        call sepm(k)
    end subroutine
end module
