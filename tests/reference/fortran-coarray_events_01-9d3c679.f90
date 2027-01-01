
type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_events_01
use, intrinsic :: iso_fortran_env, only: event_type
implicit none
type :: my_type
    type(event_type), dimension(4) :: evts
end type my_type
integer(8) :: __caf_buffer
integer(4) :: __caf_image
integer(4) :: __caf_image1
integer(4) :: __caf_image2
integer(8) :: __event_query_count
integer(8) :: __event_query_count1
integer(4) :: __event_query_stat
integer(4) :: c
integer(8) :: c8
integer(8), pointer :: c8s
type(event_type), pointer :: ev
type(event_type), dimension(:), pointer :: evs
type(my_type), dimension(:), pointer :: foo
character(len=64, kind=1) :: msg
integer(4) :: stat
integer(2) :: stat2
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
call __module_4_prif_prif_event_post_indirect(__lfortran_caf_initial_image_index, int(transfer(c_loc(ev), 0_8), kind=8))
call __module_4_prif_prif_initial_team_index(__cac_ev__coarray_handle, [int(2, kind=8)], __caf_image)
call __module_4_prif_prif_event_post(__caf_image, __cac_ev__coarray_handle, 0_8, stat, msg)
call __module_4_prif_prif_initial_team_index(__cac_evs__coarray_handle, [int(1, kind=8)], __caf_image1)
call __module_4_prif_prif_event_post(__caf_image1, __cac_evs__coarray_handle, 0_8 + (int(2, kind=8) - lbound(evs, 1,&
         kind=8))*1_8*64_8)
call __module_4_prif_prif_event_wait(c_loc(ev))
call __module_4_prif_prif_event_wait(c_loc(evs(3)), int(2, kind=8), stat)
call __module_4_prif_prif_event_query(c_loc(ev), __event_query_count)
c = int(__event_query_count, kind=4)
call __module_4_prif_prif_event_query(c_loc(evs(2)), c8, stat)
call __module_4_prif_prif_event_wait(c_loc(foo(2)%evts(3)))
call __module_4_prif_prif_event_query(c_loc(foo(2)%evts(3)), __event_query_count1, __event_query_stat)
c = int(__event_query_count1, kind=4)
stat2 = int(__event_query_stat, kind=2)
call __module_4_prif_prif_initial_team_index(__cac_c8s__coarray_handle, [int(2, kind=8)], __caf_image2)
call __module_4_prif_prif_get(__caf_image2, __cac_c8s__coarray_handle, 0_8, c_loc(__caf_buffer), 8_8)
call __module_4_prif_prif_event_query(c_loc(ev), __caf_buffer)
call __module_4_prif_prif_put(__caf_image2, __cac_c8s__coarray_handle, 0_8, c_loc(__caf_buffer), 8_8)
call __module_4_prif_prif_stop(.false.)

contains

subroutine __lfortran_global_init_coarray_events_01()
    integer(4) :: __1_intent_out_init_idx_
    integer(4) :: __1_intent_out_init_idx_1
    integer(4) :: __1_intent_out_init_idx_2
    logical(4), save :: __lfortran_global_init_done = .false.
    if (.not. __lfortran_global_init_done) then
        __lfortran_global_init_done = .true.
        call __module_4_prif_prif_init()
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 8_8, null(), __cac_c8s__coarray_handle,&
         __cac_c8s__coarray_data)
        call c_f_pointer(__cac_c8s__coarray_data, c8s)
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 64_8, null(), __cac_ev__coarray_handle,&
         __cac_ev__coarray_data)
        call c_f_pointer(__cac_ev__coarray_data, ev)
        ev%__m1 = 0_8
        ev%__m2 = 0_8
        ev%__m3 = 0_8
        ev%__m4 = 0_8
        ev%__m5 = 0_8
        ev%__m6 = 0_8
        ev%__m7 = 0_8
        ev%__m8 = 0_8
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 64_8*int(3, kind=8), null(),&
         __cac_evs__coarray_handle, __cac_evs__coarray_data)
        call c_f_pointer(__cac_evs__coarray_data, evs, [3], [1])
        do __1_intent_out_init_idx_ = lbound(evs, 1), ubound(evs, 1)
            evs(__1_intent_out_init_idx_)%__m1 = 0_8
            evs(__1_intent_out_init_idx_)%__m2 = 0_8
            evs(__1_intent_out_init_idx_)%__m3 = 0_8
            evs(__1_intent_out_init_idx_)%__m4 = 0_8
            evs(__1_intent_out_init_idx_)%__m5 = 0_8
            evs(__1_intent_out_init_idx_)%__m6 = 0_8
            evs(__1_intent_out_init_idx_)%__m7 = 0_8
            evs(__1_intent_out_init_idx_)%__m8 = 0_8
        end do
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 256_8*int(2, kind=8), null(),&
         __cac_foo__coarray_handle, __cac_foo__coarray_data)
        call c_f_pointer(__cac_foo__coarray_data, foo, [2], [1])
        do __1_intent_out_init_idx_1 = lbound(foo, 1), ubound(foo, 1)
            do __1_intent_out_init_idx_2 = 1, 4 - 1 + 1
                foo(__1_intent_out_init_idx_1)%evts(__1_intent_out_init_idx_2)%__m1 = 0_8
                foo(__1_intent_out_init_idx_1)%evts(__1_intent_out_init_idx_2)%__m2 = 0_8
                foo(__1_intent_out_init_idx_1)%evts(__1_intent_out_init_idx_2)%__m3 = 0_8
                foo(__1_intent_out_init_idx_1)%evts(__1_intent_out_init_idx_2)%__m4 = 0_8
                foo(__1_intent_out_init_idx_1)%evts(__1_intent_out_init_idx_2)%__m5 = 0_8
                foo(__1_intent_out_init_idx_1)%evts(__1_intent_out_init_idx_2)%__m6 = 0_8
                foo(__1_intent_out_init_idx_1)%evts(__1_intent_out_init_idx_2)%__m7 = 0_8
                foo(__1_intent_out_init_idx_1)%evts(__1_intent_out_init_idx_2)%__m8 = 0_8
            end do
        end do
        call __module_4_prif_prif_sync_all()
    end if
end subroutine __lfortran_global_init_coarray_events_01

interface
    subroutine __module_4_prif_prif_allocate_coarray(lcobounds, ucobounds, size_in_bytes, final_proc, coarray_handle,&
         allocated_memory, stat, errmsg, errmsg_alloc)
        type(c_ptr), intent(out) :: allocated_memory
        type(prif_coarray_handle), intent(out) :: coarray_handle
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        procedure(prif_coarray_cleanup_interface), pointer, intent(in) :: final_proc
        integer(8), dimension(:), intent(in) :: lcobounds
        integer(8), intent(in) :: size_in_bytes
        integer(4), intent(out), optional :: stat
        integer(8), dimension(:), intent(in) :: ucobounds
    end subroutine __module_4_prif_prif_allocate_coarray
end interface

interface
    subroutine __module_4_prif_prif_event_post(image_num, coarray_handle, offset, stat, errmsg, errmsg_alloc)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(in) :: image_num
        integer(8), intent(in) :: offset
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_event_post
end interface

interface
    subroutine __module_4_prif_prif_event_post_indirect(image_num, event_var_ptr, stat, errmsg, errmsg_alloc)
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(8), intent(in) :: event_var_ptr
        integer(4), intent(in) :: image_num
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_event_post_indirect
end interface

interface
    subroutine __module_4_prif_prif_event_query(event_var_ptr, count, stat)
        integer(8), intent(out) :: count
        type(c_ptr), intent(in) :: event_var_ptr
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_event_query
end interface

interface
    subroutine __module_4_prif_prif_event_wait(event_var_ptr, until_count, stat, errmsg, errmsg_alloc)
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        type(c_ptr), intent(in) :: event_var_ptr
        integer(4), intent(out), optional :: stat
        integer(8), intent(in), optional :: until_count
    end subroutine __module_4_prif_prif_event_wait
end interface

interface
    subroutine __module_4_prif_prif_get(image_num, coarray_handle, offset, current_image_buffer, size_in_bytes, stat,&
         errmsg, errmsg_alloc)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        type(c_ptr), intent(in) :: current_image_buffer
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(in) :: image_num
        integer(8), intent(in) :: offset
        integer(8), intent(in) :: size_in_bytes
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_get
end interface

interface
    subroutine __module_4_prif_prif_init(stat)
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_init
end interface

interface
    subroutine __module_4_prif_prif_initial_team_index(coarray_handle, sub, initial_team_index, stat)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        integer(4), intent(out) :: initial_team_index
        integer(4), intent(out), optional :: stat
        integer(8), dimension(:), intent(in) :: sub
    end subroutine __module_4_prif_prif_initial_team_index
end interface

interface
    subroutine __module_4_prif_prif_put(image_num, coarray_handle, offset, current_image_buffer, size_in_bytes, stat,&
         errmsg, errmsg_alloc)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        type(c_ptr), intent(in) :: current_image_buffer
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(in) :: image_num
        integer(8), intent(in) :: offset
        integer(8), intent(in) :: size_in_bytes
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_put
end interface

interface
    subroutine __module_4_prif_prif_stop(quiet, stop_code_int, stop_code_char)
        logical(1), intent(in) :: quiet
        character(len=*, kind=1), intent(in), optional :: stop_code_char
        integer(4), intent(in), optional :: stop_code_int
    end subroutine __module_4_prif_prif_stop
end interface

interface
    subroutine __module_4_prif_prif_sync_all(stat, errmsg, errmsg_alloc)
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_sync_all
end interface

interface
    subroutine __module_4_prif_prif_this_image_no_coarray(team, this_image)
        type(__module_4_prif_prif_team_type), intent(in), optional :: team
        integer(4), intent(out) :: this_image
    end subroutine __module_4_prif_prif_this_image_no_coarray
end interface

interface
    subroutine prif_coarray_cleanup_interface(handle) bind(c)
        type(prif_coarray_handle), intent(in), value :: handle
    end subroutine prif_coarray_cleanup_interface
end interface

end program coarray_events_01
