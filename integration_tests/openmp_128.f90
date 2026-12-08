program openmp_128
use omp_lib
implicit none

integer(kind=omp_lock_kind) :: lk, locks(2)
integer(kind=omp_nest_lock_kind) :: nlk, nlocks(2)
integer(kind=omp_lock_kind), parameter :: lock_sentinel = int(z'11223344', omp_lock_kind)
integer(kind=omp_nest_lock_kind), parameter :: nest_sentinel = int(z'11223344', omp_nest_lock_kind)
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

! Verify lock and nested lock operations do not overflow adjacent array elements
locks(1) = 0
locks(2) = lock_sentinel
call omp_init_lock(locks(1))
if (locks(2) /= lock_sentinel) error stop 13
call omp_set_lock(locks(1))
if (locks(2) /= lock_sentinel) error stop 14
if (omp_test_lock(locks(1))) error stop 15
if (locks(2) /= lock_sentinel) error stop 16
call omp_unset_lock(locks(1))
if (locks(2) /= lock_sentinel) error stop 17
call omp_destroy_lock(locks(1))
if (locks(2) /= lock_sentinel) error stop 18

nlocks(1) = 0
nlocks(2) = nest_sentinel
call omp_init_nest_lock(nlocks(1))
if (nlocks(2) /= nest_sentinel) error stop 19
call omp_set_nest_lock(nlocks(1))
if (nlocks(2) /= nest_sentinel) error stop 20
depth = omp_test_nest_lock(nlocks(1))
if (depth /= 2) error stop 21
if (nlocks(2) /= nest_sentinel) error stop 22
call omp_unset_nest_lock(nlocks(1))
call omp_unset_nest_lock(nlocks(1))
if (nlocks(2) /= nest_sentinel) error stop 23
call omp_destroy_nest_lock(nlocks(1))
if (nlocks(2) /= nest_sentinel) error stop 24

print *, "ok"
end program openmp_128
