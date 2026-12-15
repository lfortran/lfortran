! Runtime error: intrinsic assignment to a nonallocatable component whose len
! type parameter differs from the expression's (10.2.1.2 (10)). The component
! is a nested len PDT whose len comes from the enclosing object's len.
program pdt_len_runtime_14
    implicit none
    type :: vec(n)
        integer, len :: n
        integer :: a(n)
    end type
    type :: holder(m)
        integer, len :: m
        type(vec(m)) :: v
    end type
    integer :: k
    k = 3 + command_argument_count()
    block
        type(holder(k)) :: h
        type(vec(k+2)) :: w
        w%a = 5
        h%v = w   ! Error: h%v%n is 3, w%n is 5
        print *, h%v%a
    end block
end program
