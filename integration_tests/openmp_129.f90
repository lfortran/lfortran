program openmp_129
    use modules_102_helper, only: helper_val
    implicit none
    integer :: x, s, i
    x = 0
!$omp parallel
    x = 1
!$omp end parallel
    if (x /= 1) error stop
    s = 0
!$omp parallel do reduction(+:s)
    do i = 1, 10
        s = s + i
    end do
!$omp end parallel do
    if (s /= 55) error stop
    if (helper_val() /= 7) error stop
    print *, x, s, helper_val()
end program openmp_129
