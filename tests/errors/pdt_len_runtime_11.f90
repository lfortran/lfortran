! Runtime error: an assumed-shape array dummy with a constant len type
! parameter associated with an array actual argument of a different len
! (15.5.2.5); the actual's len is only known at run time.
module pdt_len_runtime_11_m
    implicit none
    type :: vec(n)
        integer, len :: n
        integer :: a(n)
    end type
contains
    integer function total(x)
        type(vec(2)), intent(in) :: x(:)
        integer :: i
        total = 0
        do i = 1, size(x)
            total = total + sum(x(i)%a)
        end do
    end function
end module

program pdt_len_runtime_11
    use pdt_len_runtime_11_m
    implicit none
    integer :: m
    m = 3 + command_argument_count()
    block
        type(vec(m)) :: y(4)
        integer :: i
        do i = 1, 4
            y(i)%a = i
        end do
        print *, total(y)   ! Error: y%n is 3, the dummy requires 2
    end block
end program
