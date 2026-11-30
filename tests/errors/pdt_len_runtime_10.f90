! Runtime error: the TSOURCE and FSOURCE arguments of MERGE shall have the
! same type parameters (16.9.139); here their len values differ at run time.
program pdt_len_runtime_10
    implicit none
    type :: vec(n)
        integer, len :: n
        integer :: a(n)
    end type
    integer :: m
    m = 2 + command_argument_count()
    block
        type(vec(m)) :: u
        type(vec(2*m)) :: v
        type(vec(:)), allocatable :: w
        u%a = 1
        v%a = 2
        w = merge(u, v, m > 1)   ! Error: u%n is 2, v%n is 4
        print *, w%n
    end block
end program
