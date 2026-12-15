! Runtime error: allocating an allocatable that is already allocated is an
! error condition (9.7.1.3); without STAT= it causes error termination
! (9.7.1.2). The object has a deferred len type parameter.
program pdt_len_runtime_12
    implicit none
    type :: vec(n)
        integer, len :: n
        integer :: a(n)
    end type
    type(vec(:)), allocatable :: x
    integer :: m
    m = 3 + command_argument_count()
    allocate(vec(m) :: x)
    allocate(vec(m+1) :: x)   ! Error: x is already allocated
    print *, x%n
end program
