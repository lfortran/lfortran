! Separate module procedures in a submodule with len PDT dummies and
! results (15.6.2.5): one body repeats the full interface, one uses the
! abbreviated MODULE PROCEDURE form. Assumed-len dummy, result len from a
! dummy's inquiry, result len from an integer dummy, and a subroutine.
module pdt_len_34_m
    implicit none

    type :: stack(cap)
        integer, len :: cap
        integer :: top = 0
        integer :: items(cap)
    end type

    interface
        module function new_stack(m) result(s)
            integer, intent(in) :: m
            type(stack(m)) :: s
        end function

        module function grown(s) result(r)
            type(stack(*)), intent(in) :: s
            type(stack(2 * s%cap)) :: r
        end function

        module subroutine push(s, v)
            type(stack(*)), intent(inout) :: s
            integer, intent(in) :: v
        end subroutine

        module integer function peek(s)
            type(stack(*)), intent(in) :: s
        end function
    end interface

end module

submodule (pdt_len_34_m) pdt_len_34_impl
    implicit none
contains

    module function new_stack(m) result(s)
        integer, intent(in) :: m
        type(stack(m)) :: s
        s%top = 0
        s%items = 0
    end function

    module procedure grown
        r%top = s%top
        r%items = 0
        r%items(1:s%cap) = s%items
    end procedure

    module procedure push
        if (s%top == s%cap) error stop "push: full"
        s%top = s%top + 1
        s%items(s%top) = v
    end procedure

    module integer function peek(s)
        type(stack(*)), intent(in) :: s
        peek = s%items(s%top)
    end function

end submodule

program pdt_len_34
    use pdt_len_34_m
    implicit none
    type(stack(2)) :: s2
    type(stack(4)) :: s4

    s2 = new_stack(2)
    call push(s2, 7)
    call push(s2, 8)
    if (peek(s2) /= 8 .or. s2%top /= 2) error stop "s2"
    s4 = grown(s2)
    if (s4%cap /= 4 .or. s4%top /= 2) error stop "grown(s2)"
    call push(s4, 9)
    if (peek(s4) /= 9 .or. any(s4%items(1:3) /= [7, 8, 9])) error stop "push(s4)"
    associate (g => grown(s4))
        if (g%cap /= 8 .or. g%top /= 3) error stop "grown(s4)"
        if (peek(g) /= 9) error stop "peek(grown(s4))"
    end associate
    associate (n => new_stack(3 + command_argument_count()))
        if (n%cap /= 3 .or. n%top /= 0) error stop "new_stack(3)"
    end associate
    print *, "ok"
end program
