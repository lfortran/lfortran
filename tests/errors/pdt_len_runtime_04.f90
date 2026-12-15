! Runtime error: intrinsic assignment to an allocatable variable whose len
! type parameter is NOT deferred requires equal len values; it is not
! reallocated to the expression's len (10.2.1.2 (10), 10.2.1.3).
program pdt_len_runtime_04
    implicit none
    type :: vec(n)
        integer, len :: n
        integer :: a(n)
    end type
    type(vec(3)), allocatable :: x
    integer :: m
    m = 4 + command_argument_count()
    block
        type(vec(m)) :: y
        y%a = 1
        x = y   ! Error: x has the nondeferred len 3, y%n is 4
        print *, x%a
    end block
end program
