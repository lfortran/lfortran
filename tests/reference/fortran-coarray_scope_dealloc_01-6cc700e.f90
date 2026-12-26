module scope_dealloc_mod
implicit none

contains

subroutine early_return(flag)
    integer(4), pointer :: a
    type(c_ptr) :: a__coarray_data
    type(prif_coarray_handle) :: a__coarray_handle
    logical(4), intent(in) :: flag
    nullify (a)
    if (associated(a)) then
        call __module_4_prif_prif_error_stop(.false.,&
         stop_code_char="Attempt to allocate an already allocated allocatable variable")
    else
        call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8, null(), a__coarray_handle,&
         a__coarray_data)
        call c_f_pointer(a__coarray_data, a)
    end if
    a = 1
    if (flag) then
        if (associated(a)) then
            call __module_4_prif_prif_deallocate_coarray(a__coarray_handle)
            nullify (a)
        end if
        return
    end if
    a = 2
    if (associated(a)) then
        call __module_4_prif_prif_deallocate_coarray(a__coarray_handle)
        nullify (a)
    end if
end subroutine early_return

subroutine explicit_dealloc()
    integer(4), pointer :: a
    type(c_ptr) :: a__coarray_data
    type(prif_coarray_handle) :: a__coarray_handle
    nullify (a)
    if (associated(a)) then
        call __module_4_prif_prif_error_stop(.false.,&
         stop_code_char="Attempt to allocate an already allocated allocatable variable")
    else
        call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8, null(), a__coarray_handle,&
         a__coarray_data)
        call c_f_pointer(a__coarray_data, a)
    end if
    if (associated(a)) then
        call __module_4_prif_prif_deallocate_coarray(a__coarray_handle)
        nullify (a)
    else
        call __module_4_prif_prif_error_stop(.false.,&
         stop_code_char="Attempt to deallocate an unallocated allocatable variable")
    end if
    if (associated(a)) then
        call __module_4_prif_prif_deallocate_coarray(a__coarray_handle)
        nullify (a)
    end if
end subroutine explicit_dealloc

subroutine not_allocated(flag)
    integer(4), pointer :: a
    type(c_ptr) :: a__coarray_data
    type(prif_coarray_handle) :: a__coarray_handle
    logical(4), intent(in) :: flag
    nullify (a)
    if (flag) then
        if (associated(a)) then
            call __module_4_prif_prif_error_stop(.false.,&
         stop_code_char="Attempt to allocate an already allocated allocatable variable")
        else
            call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8, null(),&
         a__coarray_handle, a__coarray_data)
            call c_f_pointer(a__coarray_data, a)
        end if
    end if
    if (associated(a)) then
        call __module_4_prif_prif_deallocate_coarray(a__coarray_handle)
        nullify (a)
    end if
end subroutine not_allocated

subroutine saved_coarray()
    integer(4), pointer, save :: a
    if (.not. associated(a)) then
        if (associated(a)) then
            call __module_4_prif_prif_error_stop(.false.,&
         stop_code_char="Attempt to allocate an already allocated allocatable variable")
        else
            call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8, null(),&
         __module_17_scope_dealloc_mod_saved_coarray_a__coarray_handle,&
         __module_17_scope_dealloc_mod_saved_coarray_a__coarray_data)
            call c_f_pointer(__module_17_scope_dealloc_mod_saved_coarray_a__coarray_data, a)
        end if
    end if
end subroutine saved_coarray

subroutine two_coarrays()
    integer(4), pointer :: a
    type(c_ptr) :: a__coarray_data
    type(prif_coarray_handle) :: a__coarray_handle
    real(4), dimension(:), pointer :: b
    type(c_ptr) :: b__coarray_data
    type(prif_coarray_handle) :: b__coarray_handle
    nullify (a, b)
    if (associated(a)) then
        call __module_4_prif_prif_error_stop(.false.,&
         stop_code_char="Attempt to allocate an already allocated allocatable variable")
    else
        call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8, null(), a__coarray_handle,&
         a__coarray_data)
        call c_f_pointer(a__coarray_data, a)
    end if
    if (associated(b)) then
        call __module_4_prif_prif_error_stop(.false.,&
         stop_code_char="Attempt to allocate an already allocated allocatable variable")
    else
        call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8*int(10, kind=8), null(),&
         b__coarray_handle, b__coarray_data)
        call c_f_pointer(b__coarray_data, b, [10], [1])
    end if
    if (associated(a)) then
        call __module_4_prif_prif_deallocate_coarray(a__coarray_handle)
        nullify (a)
    end if
    if (associated(b)) then
        call __module_4_prif_prif_deallocate_coarray(b__coarray_handle)
        nullify (b)
    end if
end subroutine two_coarrays

integer(4) function with_result() result(r)
    integer(4), pointer :: a
    type(c_ptr) :: a__coarray_data
    type(prif_coarray_handle) :: a__coarray_handle
    nullify (a)
    if (associated(a)) then
        call __module_4_prif_prif_error_stop(.false.,&
         stop_code_char="Attempt to allocate an already allocated allocatable variable")
    else
        call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8, null(), a__coarray_handle,&
         a__coarray_data)
        call c_f_pointer(a__coarray_data, a)
    end if
    a = 3
    r = a
    if (associated(a)) then
        call __module_4_prif_prif_deallocate_coarray(a__coarray_handle)
        nullify (a)
    end if
end function with_result

end module scope_dealloc_mod

type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_scope_dealloc_01
use scope_dealloc_mod, only: early_return
use scope_dealloc_mod, only: explicit_dealloc
use scope_dealloc_mod, only: not_allocated
use scope_dealloc_mod, only: saved_coarray
use scope_dealloc_mod, only: two_coarrays
use scope_dealloc_mod, only: with_result
implicit none
integer(4) :: r
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
call early_return(.true.)
call early_return(.false.)
call not_allocated(.true.)
call not_allocated(.false.)
call two_coarrays()
call explicit_dealloc()
call saved_coarray()
r = with_result()
if (r /= 3) then
    call __module_4_prif_prif_error_stop(.false., 1)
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

end program coarray_scope_dealloc_01
