! Runtime error: ALLOCATE with SOURCE= whose len value differs from the
! nondeferred len of the allocate-object is an error condition; without
! STAT= it causes error termination (9.7.1.2).
program pdt_len_runtime_06
    implicit none
    type :: vec(n)
        integer, len :: n
        real :: a(n)
    end type
    type(vec(3)), allocatable :: x
    integer :: m
    m = 5 + command_argument_count()
    block
        type(vec(m)) :: src
        src%a = 2
        allocate(x, source=src)   ! Error: the declared len is 3, the source len is 5
    end block
    print *, "must not be reached"
end program
