program openmp_128
use omp_lib
implicit none

integer(kind=omp_lock_kind) :: lk
integer(kind=omp_nest_lock_kind) :: nlk
integer :: i, counter, depth
logical :: acquired

if (omp_lock_kind <= 0) error stop 1
if (omp_nest_lock_kind <= 0) error stop 2
if (kind(lk) /= omp_lock_kind) error stop 3
if (kind(nlk) /= omp_nest_lock_kind) error stop 4

call omp_init_lock(lk)
acquired = omp_test_lock(lk)
if (.not. acquired) error stop 5
acquired = omp_test_lock(lk)
if (acquired) error stop 6
call omp_unset_lock(lk)

call omp_set_lock(lk)
acquired = omp_test_lock(lk)
if (acquired) error stop 7
call omp_unset_lock(lk)

counter = 0
!$omp parallel num_threads(4) private(i) shared(lk, counter)
do i = 1, 100
    call omp_set_lock(lk)
    counter = counter + 1
    call omp_unset_lock(lk)
end do
!$omp end parallel
if (counter /= 400) error stop 8

call omp_destroy_lock(lk)

call omp_init_nest_lock(nlk)
depth = omp_test_nest_lock(nlk)
if (depth /= 1) error stop 9
depth = omp_test_nest_lock(nlk)
if (depth /= 2) error stop 10
call omp_set_nest_lock(nlk)
depth = omp_test_nest_lock(nlk)
if (depth /= 4) error stop 11
call omp_unset_nest_lock(nlk)
call omp_unset_nest_lock(nlk)
call omp_unset_nest_lock(nlk)
call omp_unset_nest_lock(nlk)

counter = 0
!$omp parallel num_threads(4) private(i) shared(nlk, counter)
do i = 1, 100
    call omp_set_nest_lock(nlk)
    call omp_set_nest_lock(nlk)
    counter = counter + 1
    call omp_unset_nest_lock(nlk)
    call omp_unset_nest_lock(nlk)
end do
!$omp end parallel
if (counter /= 400) error stop 12

call omp_destroy_nest_lock(nlk)

print *, "ok"
end program openmp_128
