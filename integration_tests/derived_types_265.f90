program derived_types_265
    ! A local derived type with default component initialization must be reset
    ! on every procedure entry, including with the C backend (#18700).
    implicit none

    type :: t
        integer :: x = 7
        integer :: y = 9
    end type

    call set_and_read(.true.)
    call set_and_read(.false.)
    call set_and_read_array(.true.)
    call set_and_read_array(.false.)

contains

    subroutine set_and_read(first)
        logical, intent(in) :: first
        type(t) :: a

        if (first) then
            a%x = 123
        else
            if (a%x /= 7) error stop
            if (a%y /= 9) error stop
        end if
    end subroutine

    subroutine set_and_read_array(first)
        logical, intent(in) :: first
        type(t) :: a(2)

        if (first) then
            a(1)%x = 123
            a(2)%y = 123
        else
            if (a(1)%x /= 7) error stop
            if (a(1)%y /= 9) error stop
            if (a(2)%x /= 7) error stop
            if (a(2)%y /= 9) error stop
        end if
    end subroutine

end program derived_types_265
