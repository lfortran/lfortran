module omp_lib
    implicit none
contains
    integer function my_extra()
        my_extra = 42
    end function my_extra
end module omp_lib

module openmp_127_helper
    implicit none
contains
    integer function helper_val()
        helper_val = 7
    end function helper_val
end module openmp_127_helper
