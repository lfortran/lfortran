! Runtime error: a deferred type parameter of an unallocated allocatable shall
! not be inquired about (9.4.5).
program pdt_len_runtime_09
    implicit none
    type :: vec(n)
        integer, len :: n
        integer :: a(n)
    end type
    type(vec(:)), allocatable :: x
    if (command_argument_count() == 0) then
        print *, x%n   ! Error: x is not allocated
    end if
end program
