! The modules of generic_name_23.
module generic_name_23_square
    implicit none
contains
    integer function area(n)
        integer, intent(in) :: n
        area = n*n
    end function

    integer function square(n)
        integer, intent(in) :: n
        square = 10*n*n
    end function

    subroutine reset(n)
        integer, intent(out) :: n
        n = 0
    end subroutine
end module

module generic_name_23_flag
    implicit none
    private
    public :: area, reset
    interface area
        module procedure area_flag
    end interface
    interface reset
        module procedure reset_flag
    end interface
contains
    integer function area_flag(l)
        logical, intent(in) :: l
        area_flag = merge(1, 0, l)
    end function

    subroutine reset_flag(l)
        logical, intent(out) :: l
        l = .false.
    end subroutine
end module

module generic_name_23_reexport
    use generic_name_23_square, only: area
end module
