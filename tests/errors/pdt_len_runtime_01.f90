! Runtime error: the len type parameter of an actual argument differs from the
! nonassumed, nondeferred len of the dummy (15.5.2.5). The dummy's len is a
! constant and the actual's len is only known at run time.
module pdt_len_runtime_01_m
    implicit none
    type :: vec(n)
        integer, len :: n
        real :: a(n)
    end type
contains
    subroutine use_three(x)
        type(vec(3)), intent(in) :: x
        print *, sum(x%a)
    end subroutine
end module

program pdt_len_runtime_01
    use pdt_len_runtime_01_m
    implicit none
    integer :: n
    n = 4 + command_argument_count()
    block
        type(vec(n)) :: y
        y%a = 1
        call use_three(y)   ! Error: y%n is 4, the dummy requires 3
    end block
end program
