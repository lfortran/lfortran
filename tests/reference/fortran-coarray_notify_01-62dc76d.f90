
type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_notify_01
use, intrinsic :: iso_fortran_env, only: notify_type
implicit none
type :: my_type
    type(notify_type), dimension(4) :: nots
end type my_type
integer(8) :: count8
type(my_type), dimension(:), pointer :: foo
character(len=64, kind=1) :: msg
type(notify_type), pointer :: n
type(notify_type), dimension(:), pointer :: ns
integer(4) :: stat
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
stat = 0
count8 = int(2, kind=8)
msg = ""
call __module_4_prif_prif_notify_wait(c_loc(n))
call __module_4_prif_prif_notify_wait(c_loc(ns(2)))
call __module_4_prif_prif_notify_wait(c_loc(foo(2)%nots(3)))
call __module_4_prif_prif_notify_wait(c_loc(n), int(2, kind=8))
call __module_4_prif_prif_notify_wait(c_loc(n), count8, stat)
call __module_4_prif_prif_notify_wait(c_loc(ns(3)), int(1, kind=8), stat, msg)
call __module_4_prif_prif_notify_wait(c_loc(foo(1)%nots(1)), count8, stat, msg)
call __module_4_prif_prif_stop(.false.)

contains

subroutine __lfortran_global_init_coarray_notify_01()
    integer(4) :: __1_intent_out_init_idx_
    integer(4) :: __1_intent_out_init_idx_1
    integer(4) :: __1_intent_out_init_idx_2
    logical(4), save :: __lfortran_global_init_done = .false.
    if (.not. __lfortran_global_init_done) then
        __lfortran_global_init_done = .true.
        call __module_4_prif_prif_init()
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 256_8*int(2, kind=8), null(),&
         __cac_foo__coarray_handle, __cac_foo__coarray_data)
        call c_f_pointer(__cac_foo__coarray_data, foo, [2], [1])
        do __1_intent_out_init_idx_ = lbound(foo, 1), ubound(foo, 1)
            do __1_intent_out_init_idx_1 = 1, 4 - 1 + 1
                foo(__1_intent_out_init_idx_)%nots(__1_intent_out_init_idx_1)%__m1 = 0_8
                foo(__1_intent_out_init_idx_)%nots(__1_intent_out_init_idx_1)%__m2 = 0_8
                foo(__1_intent_out_init_idx_)%nots(__1_intent_out_init_idx_1)%__m3 = 0_8
                foo(__1_intent_out_init_idx_)%nots(__1_intent_out_init_idx_1)%__m4 = 0_8
                foo(__1_intent_out_init_idx_)%nots(__1_intent_out_init_idx_1)%__m5 = 0_8
                foo(__1_intent_out_init_idx_)%nots(__1_intent_out_init_idx_1)%__m6 = 0_8
                foo(__1_intent_out_init_idx_)%nots(__1_intent_out_init_idx_1)%__m7 = 0_8
                foo(__1_intent_out_init_idx_)%nots(__1_intent_out_init_idx_1)%__m8 = 0_8
            end do
        end do
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 64_8, null(), __cac_n__coarray_handle,&
         __cac_n__coarray_data)
        call c_f_pointer(__cac_n__coarray_data, n)
        n%__m1 = 0_8
        n%__m2 = 0_8
        n%__m3 = 0_8
        n%__m4 = 0_8
        n%__m5 = 0_8
        n%__m6 = 0_8
        n%__m7 = 0_8
        n%__m8 = 0_8
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 64_8*int(3, kind=8), null(),&
         __cac_ns__coarray_handle, __cac_ns__coarray_data)
        call c_f_pointer(__cac_ns__coarray_data, ns, [3], [1])
        do __1_intent_out_init_idx_2 = lbound(ns, 1), ubound(ns, 1)
            ns(__1_intent_out_init_idx_2)%__m1 = 0_8
            ns(__1_intent_out_init_idx_2)%__m2 = 0_8
            ns(__1_intent_out_init_idx_2)%__m3 = 0_8
            ns(__1_intent_out_init_idx_2)%__m4 = 0_8
            ns(__1_intent_out_init_idx_2)%__m5 = 0_8
            ns(__1_intent_out_init_idx_2)%__m6 = 0_8
            ns(__1_intent_out_init_idx_2)%__m7 = 0_8
            ns(__1_intent_out_init_idx_2)%__m8 = 0_8
        end do
        call __module_4_prif_prif_sync_all()
    end if
end subroutine __lfortran_global_init_coarray_notify_01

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
    subroutine __module_4_prif_prif_init(stat)
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_init
end interface

interface
    subroutine __module_4_prif_prif_notify_wait(notify_var_ptr, until_count, stat, errmsg, errmsg_alloc)
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        type(c_ptr), intent(in) :: notify_var_ptr
        integer(4), intent(out), optional :: stat
        integer(8), intent(in), optional :: until_count
    end subroutine __module_4_prif_prif_notify_wait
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

end program coarray_notify_01
