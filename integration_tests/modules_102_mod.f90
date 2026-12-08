module omp_lib
    implicit none
    integer, parameter :: my_omp_const = 7
contains
    integer function my_extra()
        my_extra = 42
    end function
end module
