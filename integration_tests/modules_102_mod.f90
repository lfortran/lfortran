module omp_lib
    implicit none
    integer, parameter :: my_omp_const = 7
    integer :: my_omp_var = 42
contains
    integer function my_extra()
        my_extra = my_omp_var
    end function
end module omp_lib

module modules_102_helper
    implicit none
contains
    integer function helper_val()
        helper_val = 7
    end function helper_val
end module modules_102_helper
