module monolithic_generic_name_01_mod
implicit none

! A generic name that is also the name of its external procedure
interface double_it
    subroutine double_it(x)
        integer, intent(inout) :: x
    end subroutine
    subroutine double_real(x)
        real, intent(inout) :: x
    end subroutine
end interface

interface cube
    integer function cube(n)
        integer, intent(in) :: n
    end function
end interface
end module
