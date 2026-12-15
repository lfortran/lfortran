! Runtime error: ALLOCATE with a type-spec whose len value differs from the
! nondeferred len in the declaration of the allocate-object is an error
! condition; without STAT= it causes error termination (9.7.1.2).
program pdt_len_runtime_05
    implicit none
    type :: vec(n)
        integer, len :: n
        real :: a(n)
    end type
    type(vec(3)), allocatable :: x
    integer :: m
    m = 4 + command_argument_count()
    allocate(vec(m) :: x)   ! Error: the declared len is 3, the type-spec gives 4
    print *, "must not be reached"
end program
