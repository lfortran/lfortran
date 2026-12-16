program openmp_max_active_levels_01
use omp_lib
implicit none

integer :: inner_level, inner_max

call omp_set_max_active_levels(2)
if (omp_get_max_active_levels() /= 2) error stop 1

inner_max = -1
!$omp parallel num_threads(2) shared(inner_max)
!$omp single
inner_max = omp_get_max_active_levels()
!$omp end single
!$omp end parallel
if (inner_max /= 2) error stop 2

call omp_set_max_active_levels(1)
if (omp_get_max_active_levels() /= 1) error stop 3

inner_level = -1
!$omp parallel num_threads(2) shared(inner_level)
!$omp parallel num_threads(2) shared(inner_level)
!$omp single
if (omp_get_ancestor_thread_num(1) == 0) inner_level = omp_get_active_level()
!$omp end single
!$omp end parallel
!$omp end parallel
if (inner_level /= 1) error stop 4

print *, "ok"
end program
