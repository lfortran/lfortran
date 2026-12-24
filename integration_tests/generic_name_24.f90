! A private generic interface of a module is not use associated: its name is
! that of the public entity of another module.

module generic_name_24_default
    implicit none
    private
    public :: from_default, listed
    interface area
        module procedure area_flag
    end interface
    interface listed
        module procedure area_flag
    end interface
contains
    integer function area_flag(l)
        logical, intent(in) :: l
        area_flag = merge(50, 0, l)
    end function

    integer function from_default()
        from_default = area(.true.)
    end function
end module

module generic_name_24_statement
    implicit none
    private :: area, area_text, reset
    interface area
        module procedure area_text
    end interface
    interface reset
        module procedure reset_text
    end interface
contains
    integer function area_text(s)
        character(*), intent(in) :: s
        area_text = len(s)
    end function

    subroutine reset_text(s)
        character(*), intent(out) :: s
        s = "-"
    end subroutine

    integer function from_statement()
        character(3) :: s
        call reset(s)
        from_statement = area(s)
        if (s /= "-") error stop
    end function
end module

module generic_name_24_square
    implicit none
contains
    integer function area(n)
        integer, intent(in) :: n
        area = n*n
    end function

    subroutine reset(n)
        integer, intent(out) :: n
        n = 0
    end subroutine
end module

module generic_name_24_generic
    implicit none
    interface area
        module procedure area_real
    end interface
contains
    integer function area_real(x)
        real, intent(in) :: x
        area_real = nint(x*x)
    end function
end module

program generic_name_24
    use generic_name_24_default
    use generic_name_24_statement
    use generic_name_24_square
    implicit none
    integer :: i
    i = 5
    call reset(i)
    if (i /= 0) error stop
    if (area(3) /= 9) error stop
    if (from_default() /= 50) error stop
    if (from_statement() /= 3) error stop
    if (listed(.true.) /= 50) error stop
    call other_order()
    call only()
    call other_generic()
    print *, "ok"
contains
    subroutine other_order()
        use generic_name_24_square
        use generic_name_24_default
        use generic_name_24_statement
        if (area(4) /= 16) error stop
    end subroutine

    subroutine only()
        use generic_name_24_default
        use generic_name_24_square, only: area
        use generic_name_24_statement
        if (area(5) /= 25) error stop
    end subroutine

    subroutine other_generic()
        use generic_name_24_default
        use generic_name_24_generic
        use generic_name_24_statement
        if (area(3.0) /= 9) error stop
    end subroutine
end program
