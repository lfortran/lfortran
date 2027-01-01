module m110_a_b
    implicit none
    integer :: c_var = 20
contains
    integer function c()
        c = 22
    end function
end module
