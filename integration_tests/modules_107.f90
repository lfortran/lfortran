module omp_lib
    implicit none
    integer :: user_val = 42
contains
    integer function my_extra()
        my_extra = user_val
    end function my_extra
end module omp_lib

program modules_107
    use omp_lib, only: my_extra, user_val
    implicit none
    if (user_val /= 42) error stop
    if (my_extra() /= 42) error stop
    print *, my_extra()
end program modules_107
