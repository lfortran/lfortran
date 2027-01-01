type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_move_alloc_01
implicit none
integer(4), dimension(:), pointer :: a
integer(4), dimension(:), pointer :: b
character(len=64, kind=1) :: msg
integer(4) :: st
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
if (associated(a)) then
    call __module_4_prif_prif_error_stop(.false.,&
         stop_code_char="Attempt to allocate an already allocated allocatable variable")
else
    call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8*int(3, kind=8), null(),&
         __cac_a__coarray_handle, __cac_a__coarray_data)
    call c_f_pointer(__cac_a__coarray_data, a, [3], [1])
end if
call __module_4_prif_prif_sync_all()
if (associated(b)) then
    call __module_4_prif_prif_deallocate_coarray(__cac_b__coarray_handle)
    nullify (b)
end if
__cac_b__coarray_handle = __cac_a__coarray_handle
__cac_b__coarray_data = __cac_a__coarray_data
b => a
nullify (a)
call __module_4_prif_prif_sync_all(st, msg)
if (st == 0) then
    if (associated(a)) then
        call __module_4_prif_prif_deallocate_coarray(__cac_a__coarray_handle, st, msg)
        if (st == 0) then
            nullify (a)
        end if
    end if
end if
if (st == 0) then
    __cac_a__coarray_handle = __cac_b__coarray_handle
    __cac_a__coarray_data = __cac_b__coarray_data
    a => b
    nullify (b)
end if
if (associated(a)) then
    call __module_4_prif_prif_deallocate_coarray(__cac_a__coarray_handle)
    nullify (a)
else
    call __module_4_prif_prif_error_stop(.false.,&
         stop_code_char="Attempt to deallocate an unallocated allocatable variable")
end if
call __module_4_prif_prif_stop(.false.)

contains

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
    subroutine __module_4_prif_prif_deallocate_coarray(coarray_handle, stat, errmsg, errmsg_alloc)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_deallocate_coarray
end interface

interface
    subroutine __module_4_prif_prif_error_stop(quiet, stop_code_int, stop_code_char)
        logical(1), intent(in) :: quiet
        character(len=*, kind=1), intent(in), optional :: stop_code_char
        integer(4), intent(in), optional :: stop_code_int
    end subroutine __module_4_prif_prif_error_stop
end interface

interface
    subroutine __module_4_prif_prif_init(stat)
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_init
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

end program coarray_move_alloc_01
