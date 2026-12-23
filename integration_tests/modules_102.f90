program modules_102
    use omp_lib, only: my_extra, my_omp_const, my_omp_var
    implicit none
    integer :: r
    r = my_extra()
    if (r /= 42) error stop
    if (my_omp_const /= 7) error stop
    if (my_omp_var /= 42) error stop
    print *, r, my_omp_const, my_omp_var
end program
