module coarray_register_02_m
    implicit none
    integer :: vals(300) = 1
contains
    subroutine count_calls()
        integer, save :: calls[*] = 5
        calls = calls + 1
    end subroutine
end module
