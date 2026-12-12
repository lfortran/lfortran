! Runtime error: intrinsic assignment to a nonallocatable variable whose len
! type parameter differs from the expression's (10.2.1.2 (10)). Unlike for
! character, there is no truncation or padding for derived types.
program pdt_len_runtime_03
    implicit none
    type :: vec(n)
        integer, len :: n
        integer :: a(n)
    end type
    integer :: n, m
    n = 3 + command_argument_count()
    m = n + 1
    block
        type(vec(n)) :: x
        type(vec(m)) :: y
        y%a = 1
        x = y   ! Error: x%n is 3, y%n is 4
        print *, x%a
    end block
end program
