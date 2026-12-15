module use_empty_only_01_m
    implicit none
    integer, parameter :: x = 42
    integer :: y = 99
    type :: t
        integer :: a = 1
    end type
contains
    integer function f()
        f = 100
    end function
end module

program use_empty_only_01
    use use_empty_only_01_m, only:
    implicit none
    type :: t
        integer :: b = 2
    end type
    integer :: x, y
    type(t) :: obj

    x = 7
    y = 8
    if (x /= 7) error stop
    if (y /= 8) error stop
    if (obj%b /= 2) error stop
    if (f() /= 200) error stop

    call sub_empty_only()
    call sub_combined_only()
contains
    integer function f()
        f = 200
    end function

    subroutine sub_empty_only()
        use use_empty_only_01_m, only:
        implicit none
        integer :: x
        x = 11
        if (x /= 11) error stop
    end subroutine

    subroutine sub_combined_only()
        use use_empty_only_01_m, only:
        use use_empty_only_01_m, only: y
        implicit none
        integer :: x
        x = 13
        if (x /= 13) error stop
        if (y /= 99) error stop
    end subroutine
end program
