program openmp_separate_compilation_01
    use openmp_separate_compilation_01_mod, only: dbl_omp_explicit, dbl_omp_assumed, dbl_dc_assumed
    implicit none
    integer :: a(4)
    real :: x(4), y(4)
    a = [1, 2, 3, 4]
    x = [1.0, 2.0, 3.0, 4.0]
    y = [1.0, 2.0, 3.0, 4.0]
    call dbl_omp_explicit(a)
    call dbl_omp_assumed(x)
    call dbl_dc_assumed(y)
    if (any(a /= [2, 4, 6, 8])) error stop 1
    if (any(abs(x - [2.0, 4.0, 6.0, 8.0]) > 1e-6)) error stop 2
    if (any(abs(y - [2.0, 4.0, 6.0, 8.0]) > 1e-6)) error stop 3
    print *, "ok"
end program openmp_separate_compilation_01
