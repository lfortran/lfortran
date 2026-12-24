! The generic interfaces that include the procedures of generic_name_23_square.
module generic_name_23_both
    use generic_name_23_square, only: area, reset
    implicit none
    private
    public :: area, reset
    interface area
        module procedure area, area_real
    end interface
    interface reset
        module procedure reset, reset_real
    end interface
contains
    integer function area_real(x)
        real, intent(in) :: x
        area_real = nint(x*x)
    end function

    subroutine reset_real(x)
        real, intent(out) :: x
        x = 0
    end subroutine
end module

module generic_name_23_renamed
    use generic_name_23_square, only: sq => square
    implicit none
    private
    public :: area
    interface area
        module procedure sq, area_text
    end interface
contains
    integer function area_text(s)
        character(*), intent(in) :: s
        area_text = len(s)
    end function
end module
