module omp_lib
use iso_c_binding, only: c_funptr, c_ptr, c_int, c_long, c_bool, c_intptr_t
implicit none

integer, parameter :: omp_lock_kind = c_intptr_t
integer, parameter :: omp_nest_lock_kind = c_intptr_t
integer, parameter :: omp_sched_kind = c_int
integer(omp_sched_kind), parameter :: omp_sched_static = 1
integer(omp_sched_kind), parameter :: omp_sched_dynamic = 2
integer(omp_sched_kind), parameter :: omp_sched_guided = 3
integer(omp_sched_kind), parameter :: omp_sched_auto = 4
integer, parameter :: omp_proc_bind_kind = c_int
integer(omp_proc_bind_kind), parameter :: omp_proc_bind_false = 0
integer(omp_proc_bind_kind), parameter :: omp_proc_bind_true = 1
integer(omp_proc_bind_kind), parameter :: omp_proc_bind_master = 2
integer(omp_proc_bind_kind), parameter :: omp_proc_bind_primary = 2
integer(omp_proc_bind_kind), parameter :: omp_proc_bind_close = 3
integer(omp_proc_bind_kind), parameter :: omp_proc_bind_spread = 4

private :: c_omp_set_dynamic, c_omp_get_dynamic, &
           c_omp_set_nested, c_omp_get_nested, c_omp_in_parallel, &
           c_omp_test_lock

interface
subroutine GOMP_parallel (fn, data, num_threads, flags) bind (C, name="GOMP_parallel")
import :: c_funptr, c_ptr, c_int
type(c_funptr), value :: fn
type(c_ptr), value :: data
integer(c_int), value :: num_threads
integer(c_int), value :: flags
end subroutine

subroutine GOMP_task(fn, data, cpyfn, arg_size, arg_align, if_clause, flags, depend) &
                         bind(C, name="GOMP_task")
      import :: c_funptr, c_ptr, c_long, c_bool, c_int
      type(c_ptr), value :: fn, data, cpyfn, depend
      integer(c_long), value :: arg_size, arg_align
      logical(c_bool), value :: if_clause
      integer(c_int), value :: flags
end subroutine

subroutine GOMP_taskwait() bind(C, name="GOMP_taskwait")
end subroutine

subroutine gomp_teams(fn, data, num_teams, thread_limit) bind(c, name="GOMP_teams_reg")
    import :: c_funptr, c_ptr, c_int
    type(c_funptr), value :: fn
    type(c_ptr), value :: data
    integer(c_int), value :: num_teams
    integer(c_int), value :: thread_limit
end subroutine gomp_teams

function omp_get_team_num() bind(c, name="omp_get_team_num")
    import :: c_int
    integer(c_int) :: omp_get_team_num
end function omp_get_team_num

function omp_get_num_teams() bind(c, name="omp_get_num_teams")
    import :: c_int
    integer(c_int) :: omp_get_num_teams
end function omp_get_num_teams

function omp_get_team_size(level) bind(c, name="omp_get_team_size")
    import :: c_int
    integer(c_int), value :: level
    integer(c_int) :: omp_get_team_size
end function omp_get_team_size

integer(c_int) function GOMP_sections_start(count) bind(C, name="GOMP_sections_start")
    import :: c_int
    integer(c_int), value :: count
end function GOMP_sections_start

integer(c_int) function GOMP_sections_next() bind(C, name="GOMP_sections_next")
    import :: c_int
end function GOMP_sections_next

subroutine GOMP_sections_end() bind(C, name="GOMP_sections_end")
end subroutine GOMP_sections_end

function GOMP_loop_static_start(start, end, incr, chunk, istart, iend) bind(C, name="GOMP_loop_static_start")
    import :: c_long, c_bool
    integer(c_long), value :: start, end, incr, chunk
    integer(c_long) :: istart, iend
    logical(c_bool) :: GOMP_loop_static_start
end function

function GOMP_loop_static_next(istart, iend) bind(C, name="GOMP_loop_static_next")
    import :: c_long, c_bool
    integer(c_long) :: istart, iend
    logical(c_bool) :: GOMP_loop_static_next
end function

function GOMP_loop_dynamic_start(start, end, incr, chunk, istart, iend) bind(C, name="GOMP_loop_dynamic_start")
    import :: c_long, c_bool
    integer(c_long), value :: start, end, incr, chunk
    integer(c_long) :: istart, iend
    logical(c_bool) :: GOMP_loop_dynamic_start
end function

function GOMP_loop_dynamic_next(istart, iend) bind(C, name="GOMP_loop_dynamic_next")
    import :: c_long, c_bool
    integer(c_long) :: istart, iend
    logical(c_bool) :: GOMP_loop_dynamic_next
end function

function GOMP_loop_runtime_start(start, end, incr, istart, iend) bind(C, name="GOMP_loop_runtime_start")
    import :: c_long, c_bool
    integer(c_long), value :: start, end, incr
    integer(c_long) :: istart, iend
    logical(c_bool) :: GOMP_loop_runtime_start
end function

function GOMP_loop_runtime_next(istart, iend) bind(C, name="GOMP_loop_runtime_next")
    import :: c_long, c_bool
    integer(c_long) :: istart, iend
    logical(c_bool) :: GOMP_loop_runtime_next
end function

function GOMP_loop_guided_start(start, end, incr, chunk, istart, iend) bind(C, name="GOMP_loop_guided_start")
    import :: c_long, c_bool
    integer(c_long), value :: start, end, incr, chunk
    integer(c_long) :: istart, iend
    logical(c_bool) :: GOMP_loop_guided_start
end function

function GOMP_loop_guided_next(istart, iend) bind(C, name="GOMP_loop_guided_next")
    import :: c_long, c_bool
    integer(c_long) :: istart, iend
    logical(c_bool) :: GOMP_loop_guided_next
end function

function GOMP_loop_auto_start(start, end, incr, istart, iend) bind(C, name="GOMP_loop_auto_start")
    import :: c_long, c_bool
    integer(c_long), value :: start, end, incr
    integer(c_long) :: istart, iend
    logical(c_bool) :: GOMP_loop_auto_start
end function

function GOMP_loop_auto_next(istart, iend) bind(C, name="GOMP_loop_auto_next")
    import :: c_long, c_bool
    integer(c_long) :: istart, iend
    logical(c_bool) :: GOMP_loop_auto_next
end function

function GOMP_loop_ordered_static_start(start, end, incr, chunk, istart, iend) &
        bind(C, name="GOMP_loop_ordered_static_start")
    import :: c_long, c_bool
    integer(c_long), value :: start, end, incr, chunk
    integer(c_long) :: istart, iend
    logical(c_bool) :: GOMP_loop_ordered_static_start
end function

function GOMP_loop_ordered_static_next(istart, iend) &
        bind(C, name="GOMP_loop_ordered_static_next")
    import :: c_long, c_bool
    integer(c_long) :: istart, iend
    logical(c_bool) :: GOMP_loop_ordered_static_next
end function

function GOMP_loop_ordered_dynamic_start(start, end, incr, chunk, istart, iend) &
        bind(C, name="GOMP_loop_ordered_dynamic_start")
    import :: c_long, c_bool
    integer(c_long), value :: start, end, incr, chunk
    integer(c_long) :: istart, iend
    logical(c_bool) :: GOMP_loop_ordered_dynamic_start
end function

function GOMP_loop_ordered_dynamic_next(istart, iend) &
        bind(C, name="GOMP_loop_ordered_dynamic_next")
    import :: c_long, c_bool
    integer(c_long) :: istart, iend
    logical(c_bool) :: GOMP_loop_ordered_dynamic_next
end function

function GOMP_loop_ordered_guided_start(start, end, incr, chunk, istart, iend) &
        bind(C, name="GOMP_loop_ordered_guided_start")
    import :: c_long, c_bool
    integer(c_long), value :: start, end, incr, chunk
    integer(c_long) :: istart, iend
    logical(c_bool) :: GOMP_loop_ordered_guided_start
end function

function GOMP_loop_ordered_guided_next(istart, iend) &
        bind(C, name="GOMP_loop_ordered_guided_next")
    import :: c_long, c_bool
    integer(c_long) :: istart, iend
    logical(c_bool) :: GOMP_loop_ordered_guided_next
end function

function GOMP_loop_ordered_runtime_start(start, end, incr, istart, iend) &
        bind(C, name="GOMP_loop_ordered_runtime_start")
    import :: c_long, c_bool
    integer(c_long), value :: start, end, incr
    integer(c_long) :: istart, iend
    logical(c_bool) :: GOMP_loop_ordered_runtime_start
end function

function GOMP_loop_ordered_runtime_next(istart, iend) &
        bind(C, name="GOMP_loop_ordered_runtime_next")
    import :: c_long, c_bool
    integer(c_long) :: istart, iend
    logical(c_bool) :: GOMP_loop_ordered_runtime_next
end function

subroutine GOMP_ordered_start() bind(C, name="GOMP_ordered_start")
end subroutine

subroutine GOMP_ordered_end() bind(C, name="GOMP_ordered_end")
end subroutine

! ---------------------- LOOP END ----------------------
subroutine GOMP_loop_end() bind(C, name="GOMP_loop_end")
end subroutine GOMP_loop_end

subroutine GOMP_loop_end_nowait() bind(C, name="GOMP_loop_end_nowait")
end subroutine GOMP_loop_end_nowait


subroutine GOMP_barrier() bind(C, name="GOMP_barrier")
end subroutine

subroutine GOMP_critical_start() bind(C, name="GOMP_critical_start")
end subroutine

subroutine GOMP_critical_end() bind(C, name="GOMP_critical_end")
end subroutine

subroutine GOMP_critical_name_start(pptr) bind(C, name="GOMP_critical_name_start")
import :: c_ptr
type(c_ptr), intent(inout) :: pptr
end subroutine

subroutine GOMP_critical_name_end(pptr) bind(C, name="GOMP_critical_name_end")
import :: c_ptr
type(c_ptr), intent(inout) :: pptr
end subroutine

function omp_get_max_threads() bind(c, name="omp_get_max_threads")
import :: c_int
integer(c_int) :: omp_get_max_threads
end function omp_get_max_threads

function omp_get_thread_num() bind(c, name="omp_get_thread_num")
import :: c_int
integer(c_int) :: omp_get_thread_num
end function omp_get_thread_num

subroutine omp_set_num_threads(n) bind(c, name="omp_set_num_threads")
import :: c_int
integer(c_int), value :: n
end subroutine omp_set_num_threads

function omp_get_num_threads() bind(c, name="omp_get_num_threads")
import :: c_int
integer(c_int) :: omp_get_num_threads
end function omp_get_num_threads

subroutine GOMP_atomic_start() bind(C, name="GOMP_atomic_start")
end subroutine

subroutine GOMP_atomic_end() bind(C, name="GOMP_atomic_end")
end subroutine

double precision function omp_get_wtime() bind(c, name="omp_get_wtime")
end function omp_get_wtime

integer function omp_get_num_procs() bind(c, name="omp_get_num_procs")
end function omp_get_num_procs

function omp_get_thread_limit() bind(c, name="omp_get_thread_limit")
    import :: c_int
    integer(c_int) :: omp_get_thread_limit
end function omp_get_thread_limit

function omp_get_level() bind(c, name="omp_get_level")
    import :: c_int
    integer(c_int) :: omp_get_level
end function omp_get_level

function omp_get_active_level() bind(c, name="omp_get_active_level")
    import :: c_int
    integer(c_int) :: omp_get_active_level
end function omp_get_active_level

function omp_get_ancestor_thread_num(level) bind(c, name="omp_get_ancestor_thread_num")
    import :: c_int
    integer(c_int), value :: level
    integer(c_int) :: omp_get_ancestor_thread_num
end function omp_get_ancestor_thread_num

subroutine omp_set_max_active_levels(max_levels) bind(c, name="omp_set_max_active_levels")
    import :: c_int
    integer(c_int), value :: max_levels
end subroutine omp_set_max_active_levels

function omp_get_max_active_levels() bind(c, name="omp_get_max_active_levels")
    import :: c_int
    integer(c_int) :: omp_get_max_active_levels
end function omp_get_max_active_levels

subroutine omp_set_schedule(kind, chunk_size) bind(c, name="omp_set_schedule")
    import :: c_int, omp_sched_kind
    integer(omp_sched_kind), value :: kind
    integer(c_int), value :: chunk_size
end subroutine omp_set_schedule

subroutine omp_get_schedule(kind, chunk_size) bind(c, name="omp_get_schedule")
    import :: c_int, omp_sched_kind
    integer(omp_sched_kind), intent(out) :: kind
    integer(c_int), intent(out) :: chunk_size
end subroutine omp_get_schedule

function omp_get_proc_bind() bind(c, name="omp_get_proc_bind")
    import :: omp_proc_bind_kind
    integer(omp_proc_bind_kind) :: omp_get_proc_bind
end function omp_get_proc_bind

function omp_get_num_places() bind(c, name="omp_get_num_places")
    import :: c_int
    integer(c_int) :: omp_get_num_places
end function omp_get_num_places

function omp_get_place_num_procs(place_num) bind(c, name="omp_get_place_num_procs")
    import :: c_int
    integer(c_int), value :: place_num
    integer(c_int) :: omp_get_place_num_procs
end function omp_get_place_num_procs

subroutine omp_get_place_proc_ids(place_num, ids) bind(c, name="omp_get_place_proc_ids")
    import :: c_int
    integer(c_int), value :: place_num
    integer(c_int), intent(out) :: ids(*)
end subroutine omp_get_place_proc_ids

subroutine c_omp_set_dynamic(dynamic_threads) bind(c, name="omp_set_dynamic")
    import :: c_int
    integer(c_int), value :: dynamic_threads
end subroutine c_omp_set_dynamic

function c_omp_get_dynamic() bind(c, name="omp_get_dynamic")
    import :: c_int
    integer(c_int) :: c_omp_get_dynamic
end function c_omp_get_dynamic

subroutine c_omp_set_nested(nested) bind(c, name="omp_set_nested")
    import :: c_int
    integer(c_int), value :: nested
end subroutine c_omp_set_nested

function c_omp_get_nested() bind(c, name="omp_get_nested")
    import :: c_int
    integer(c_int) :: c_omp_get_nested
end function c_omp_get_nested

function c_omp_in_parallel() bind(c, name="omp_in_parallel")
    import :: c_int
    integer(c_int) :: c_omp_in_parallel
end function c_omp_in_parallel

subroutine omp_init_lock(svar) bind(c, name="omp_init_lock_")
    import :: omp_lock_kind
    integer(omp_lock_kind), intent(out) :: svar
end subroutine omp_init_lock

subroutine omp_destroy_lock(svar) bind(c, name="omp_destroy_lock_")
    import :: omp_lock_kind
    integer(omp_lock_kind), intent(inout) :: svar
end subroutine omp_destroy_lock

subroutine omp_set_lock(svar) bind(c, name="omp_set_lock_")
    import :: omp_lock_kind
    integer(omp_lock_kind), intent(inout) :: svar
end subroutine omp_set_lock

subroutine omp_unset_lock(svar) bind(c, name="omp_unset_lock_")
    import :: omp_lock_kind
    integer(omp_lock_kind), intent(inout) :: svar
end subroutine omp_unset_lock

function c_omp_test_lock(svar) bind(c, name="omp_test_lock_")
    import :: c_int, omp_lock_kind
    integer(omp_lock_kind), intent(inout) :: svar
    integer(c_int) :: c_omp_test_lock
end function c_omp_test_lock

subroutine omp_init_nest_lock(nvar) bind(c, name="omp_init_nest_lock_")
    import :: omp_nest_lock_kind
    integer(omp_nest_lock_kind), intent(out) :: nvar
end subroutine omp_init_nest_lock

subroutine omp_destroy_nest_lock(nvar) bind(c, name="omp_destroy_nest_lock_")
    import :: omp_nest_lock_kind
    integer(omp_nest_lock_kind), intent(inout) :: nvar
end subroutine omp_destroy_nest_lock

subroutine omp_set_nest_lock(nvar) bind(c, name="omp_set_nest_lock_")
    import :: omp_nest_lock_kind
    integer(omp_nest_lock_kind), intent(inout) :: nvar
end subroutine omp_set_nest_lock

subroutine omp_unset_nest_lock(nvar) bind(c, name="omp_unset_nest_lock_")
    import :: omp_nest_lock_kind
    integer(omp_nest_lock_kind), intent(inout) :: nvar
end subroutine omp_unset_nest_lock

function omp_test_nest_lock(nvar) bind(c, name="omp_test_nest_lock_")
    import :: c_int, omp_nest_lock_kind
    integer(omp_nest_lock_kind), intent(inout) :: nvar
    integer(c_int) :: omp_test_nest_lock
end function omp_test_nest_lock

end interface

contains

subroutine omp_set_dynamic(dynamic_threads)
    logical, intent(in) :: dynamic_threads
    if (dynamic_threads) then
        call c_omp_set_dynamic(1_c_int)
    else
        call c_omp_set_dynamic(0_c_int)
    end if
end subroutine omp_set_dynamic

logical function omp_get_dynamic()
    omp_get_dynamic = (c_omp_get_dynamic() /= 0_c_int)
end function omp_get_dynamic

subroutine omp_set_nested(nested)
    logical, intent(in) :: nested
    if (nested) then
        call c_omp_set_nested(1_c_int)
    else
        call c_omp_set_nested(0_c_int)
    end if
end subroutine omp_set_nested

logical function omp_get_nested()
    omp_get_nested = (c_omp_get_nested() /= 0_c_int)
end function omp_get_nested

logical function omp_in_parallel()
    omp_in_parallel = (c_omp_in_parallel() /= 0_c_int)
end function omp_in_parallel

logical function omp_test_lock(svar)
    integer(omp_lock_kind), intent(inout) :: svar
    omp_test_lock = (c_omp_test_lock(svar) /= 0_c_int)
end function omp_test_lock

end module
