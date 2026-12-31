
type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_notify_put_01
use, intrinsic :: iso_fortran_env, only: notify_type
implicit none
integer(4) :: __caf_buffer
integer(4) :: __caf_image
type(notify_type), pointer :: n
integer(4), pointer :: x
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
call __module_4_prif_prif_initial_team_index(__cac_x__coarray_handle, [int(2, kind=8)], __caf_image)
__caf_buffer = 1
call __module_4_prif_prif_put_with_notify(__caf_image, __cac_x__coarray_handle, 0_8, c_loc(__caf_buffer), 4_8,&
         __cac_n__coarray_handle, 0_8)
call __module_4_prif_prif_stop(.false.)

contains

subroutine __lfortran_global_init_coarray_notify_put_01()
    logical(4), save :: __lfortran_global_init_done = .false.
    if (.not. __lfortran_global_init_done) then
        __lfortran_global_init_done = .true.
        call __module_4_prif_prif_init()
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
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(), __cac_x__coarray_handle,&
         __cac_x__coarray_data)
        call c_f_pointer(__cac_x__coarray_data, x)
        call __module_4_prif_prif_sync_all()
    end if
end subroutine __lfortran_global_init_coarray_notify_put_01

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
    subroutine __module_4_prif_prif_initial_team_index(coarray_handle, sub, initial_team_index, stat)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        integer(4), intent(out) :: initial_team_index
        integer(4), intent(out), optional :: stat
        integer(8), dimension(:), intent(in) :: sub
    end subroutine __module_4_prif_prif_initial_team_index
end interface

interface
    subroutine __module_4_prif_prif_put_with_notify(image_num, coarray_handle, offset, current_image_buffer,&
         size_in_bytes, notify_coarray_handle, notify_offset, stat, errmsg, errmsg_alloc)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        type(c_ptr), intent(in) :: current_image_buffer
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(in) :: image_num
        type(prif_coarray_handle), intent(in) :: notify_coarray_handle
        integer(8), intent(in) :: notify_offset
        integer(8), intent(in) :: offset
        integer(8), intent(in) :: size_in_bytes
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_put_with_notify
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

end program coarray_notify_put_01
