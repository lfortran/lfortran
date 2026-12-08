program openmp_127
use omp_lib
implicit none

integer(omp_sched_kind) :: k
integer :: chunk, lvl, alvl, anc0, anc1, anc_bad
logical :: in_par

call omp_set_dynamic(.false.)
if (omp_get_dynamic()) error stop 1
call omp_set_dynamic(.true.)
if (.not. omp_get_dynamic()) error stop 2
call omp_set_dynamic(.false.)
if (omp_get_dynamic()) error stop 3

call omp_set_nested(.false.)
if (omp_get_nested()) error stop 4
call omp_set_nested(.true.)
if (.not. omp_get_nested()) error stop 5
call omp_set_nested(.false.)
if (omp_get_nested()) error stop 6

if (omp_in_parallel()) error stop 7
if (omp_get_thread_limit() < 1) error stop 8
if (omp_get_level() /= 0) error stop 9
if (omp_get_active_level() /= 0) error stop 10
if (omp_get_ancestor_thread_num(0) /= 0) error stop 11
if (omp_get_ancestor_thread_num(-1) /= -1) error stop 12
if (omp_get_ancestor_thread_num(1) /= -1) error stop 13

in_par = .false.
lvl = -1
alvl = -1
anc0 = -1
anc1 = -1
anc_bad = 0
!$omp parallel num_threads(2) shared(in_par, lvl, alvl, anc0, anc1, anc_bad)
!$omp single
in_par = omp_in_parallel()
lvl = omp_get_level()
alvl = omp_get_active_level()
anc0 = omp_get_ancestor_thread_num(0)
anc1 = omp_get_ancestor_thread_num(1) - omp_get_thread_num()
anc_bad = omp_get_ancestor_thread_num(2)
!$omp end single
!$omp end parallel

if (.not. in_par) error stop 14
if (lvl /= 1) error stop 15
if (alvl /= 1) error stop 16
if (anc0 /= 0) error stop 17
if (anc1 /= 0) error stop 18
if (anc_bad /= -1) error stop 19

call omp_set_schedule(omp_sched_static, 4)
call omp_get_schedule(k, chunk)
if (k /= omp_sched_static .or. chunk /= 4) error stop 20

call omp_set_schedule(omp_sched_dynamic, 2)
call omp_get_schedule(k, chunk)
if (k /= omp_sched_dynamic .or. chunk /= 2) error stop 21

call omp_set_schedule(omp_sched_guided, 3)
call omp_get_schedule(k, chunk)
if (k /= omp_sched_guided .or. chunk /= 3) error stop 22

call omp_set_schedule(omp_sched_auto, 0)
call omp_get_schedule(k, chunk)
if (k /= omp_sched_auto) error stop 23

print *, "ok"
end program
