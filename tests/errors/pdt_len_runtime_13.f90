! Runtime error: the BOUNDARY argument of EOSHIFT shall have the same type
! parameters as ARRAY (16.9.77); here their len values differ at run time.
program pdt_len_runtime_13
    implicit none
    type :: vec(n)
        integer, len :: n
        integer :: a(n)
    end type
    integer :: m
    m = 2 + command_argument_count()
    block
        type(vec(m)) :: arr(3), res(3)
        type(vec(m+1)) :: bnd
        integer :: i
        do i = 1, 3
            arr(i)%a = i
        end do
        bnd%a = 0
        res = eoshift(arr, 1, bnd)   ! Error: arr%n is 2, bnd%n is 3
        print *, res(3)%a
    end block
end program
