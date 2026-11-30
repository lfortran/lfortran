! Runtime error: pointer assignment where a nondeferred len type parameter of
! the pointer differs from the target's (10.2.2.3). The target's len is only
! known at run time.
program pdt_len_runtime_07
    implicit none
    type :: vec(n)
        integer, len :: n
        integer :: a(n)
    end type
    type(vec(3)), pointer :: p
    type(vec(:)), allocatable, target :: t
    integer :: m
    m = 6 + command_argument_count()
    allocate(vec(m) :: t)
    t%a = 1
    p => t   ! Error: p has len 3, the target has len 6
    print *, p%a
end program
