module m110_a
    implicit none
    integer :: b_c_var = 10
contains
    integer function b_c()
        b_c = 11
    end function
end module
