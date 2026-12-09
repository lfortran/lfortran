#define OMP_SHARED(v) shared(v)
#define NUM_THREADS 2
#define VAL 10
program cpp_pre_184
    implicit none
    integer :: d, i
    d = 0
!$omp parallel do OMP_SHARED(d) private(i) num_threads(NUM_THREADS)
    do i = 1, 4
        if (i == 1) d = VAL
    end do
!$omp end parallel do
    if (d /= 10) error stop 1
end program cpp_pre_184
