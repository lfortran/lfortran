! Runtime error: without a type-spec, the ac-value expressions of an array
! constructor shall have the same len type parameter values (7.8; C7120 only
! constrains the kind parameters). Here the lens are 2 and 3.
program pdt_len_runtime_08
    implicit none
    type :: vec(n)
        integer, len :: n
        integer :: a(n)
    end type
    type(vec(:)), allocatable :: arr(:)
    integer :: m
    m = 2 + command_argument_count()
    block
        type(vec(m)) :: u
        type(vec(m+1)) :: v
        u%a = 1
        v%a = 2
        arr = [u, v]   ! Error: u%n is 2, v%n is 3
    end block
    print *, size(arr)
end program
