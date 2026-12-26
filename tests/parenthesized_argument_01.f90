program parenthesized_argument_01
    implicit none
    integer :: n
    n = 1
    call show((n))
contains
    subroutine show(x)
        integer, intent(in) :: x
        print *, x
    end subroutine
end program
