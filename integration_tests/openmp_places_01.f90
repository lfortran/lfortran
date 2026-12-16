program openmp_places_01
! OpenMP 4.5 places routines and omp_get_proc_bind from omp_lib
use omp_lib, only: omp_proc_bind_kind, omp_proc_bind_false, &
    omp_proc_bind_true, omp_proc_bind_master, omp_proc_bind_close, &
    omp_proc_bind_spread, omp_get_proc_bind, omp_get_num_places, &
    omp_get_place_num_procs, omp_get_place_proc_ids
implicit none
integer(omp_proc_bind_kind) :: pb
integer :: np, n, i
integer, allocatable :: ids(:)

if (omp_proc_bind_false /= 0) error stop
if (omp_proc_bind_true /= 1) error stop
if (omp_proc_bind_master /= 2) error stop
if (omp_proc_bind_close /= 3) error stop
if (omp_proc_bind_spread /= 4) error stop

pb = omp_get_proc_bind()
if (pb < omp_proc_bind_false .or. pb > omp_proc_bind_spread) error stop

np = omp_get_num_places()
if (np < 0) error stop

do i = 0, np - 1
    n = omp_get_place_num_procs(i)
    if (n < 0) error stop
    allocate(ids(n))
    ids = -1
    if (n > 0) call omp_get_place_proc_ids(i, ids)
    if (any(ids < 0)) error stop
    deallocate(ids)
end do

! Out-of-range place numbers report zero processors
if (omp_get_place_num_procs(np) /= 0) error stop

print *, "ok"
end program
