type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_block_exit_01
implicit none
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
print *, f_if(1) + f_select(1)
call __module_4_prif_prif_stop(.false.)

contains

integer(4) function f_if(mode) result(res)
    integer(4), intent(in) :: mode
    res = 0
    if (mode < 5) then
        blk : block
            integer(4), dimension(:), pointer :: a
            type(c_ptr) :: a__coarray_data
            type(prif_coarray_handle) :: a__coarray_handle
            nullify (a)
            if (associated(a)) then
                call __module_4_prif_prif_error_stop(.false.,&
         stop_code_char="Attempt to allocate an already allocated allocatable variable")
            else
                call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8*int(10, kind=8),&
         null(), a__coarray_handle, a__coarray_data)
                call c_f_pointer(a__coarray_data, a, [10], [1])
            end if
            if (mode == 1) then
                if (associated(a)) then
                    call __module_4_prif_prif_deallocate_coarray(a__coarray_handle)
                    nullify (a)
                end if
                exit ifc
            end if
            res = 1
            if (associated(a)) then
                call __module_4_prif_prif_deallocate_coarray(a__coarray_handle)
                nullify (a)
            end if
        end block blk
    end if
end function f_if

integer(4) function f_select(mode) result(res)
    integer(4), intent(in) :: mode
    res = 0
    select case (mode)
        case default
            blk : block
                integer(4), dimension(:), pointer :: a
                type(c_ptr) :: a__coarray_data
                type(prif_coarray_handle) :: a__coarray_handle
                nullify (a)
                if (associated(a)) then
                    call __module_4_prif_prif_error_stop(.false.,&
         stop_code_char="Attempt to allocate an already allocated allocatable variable")
                else
                    call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8*int(10, kind=8),&
         null(), a__coarray_handle, a__coarray_data)
                    call c_f_pointer(a__coarray_data, a, [10], [1])
                end if
                if (mode == 1) then
                    if (associated(a)) then
                        call __module_4_prif_prif_deallocate_coarray(a__coarray_handle)
                        nullify (a)
                    end if
                    exit sel
                end if
                res = 1
                if (associated(a)) then
                    call __module_4_prif_prif_deallocate_coarray(a__coarray_handle)
                    nullify (a)
                end if
            end block blk
    end select
end function f_select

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

end program coarray_block_exit_01
