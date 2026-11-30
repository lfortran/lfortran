! Runtime error: a dummy's len type parameter is given by a specification
! expression (another dummy) whose value differs from the actual argument's
! len type parameter (15.5.2.5).
module pdt_len_runtime_02_m
    implicit none
    type :: vec(n)
        integer, len :: n
        integer :: a(n)
    end type
contains
    subroutine show(m, x)
        integer, intent(in) :: m
        type(vec(m)), intent(in) :: x
        print *, x%a
    end subroutine
end module

program pdt_len_runtime_02
    use pdt_len_runtime_02_m
    implicit none
    type(vec(5)) :: y
    integer :: m
    y%a = 7
    m = 2 + command_argument_count()
    call show(m, y)   ! Error: the dummy len is 2, the actual len is 5
end program
