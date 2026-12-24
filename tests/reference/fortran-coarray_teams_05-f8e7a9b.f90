
type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_teams_05
implicit none
integer(4), pointer :: a
type(__module_4_prif_prif_team_type) :: team
integer(4), pointer :: y
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
if (associated(y)) then
    call __module_4_prif_prif_error_stop(.false.,&
         stop_code_char="Attempt to allocate an already allocated allocatable variable")
else
    call __module_4_prif_prif_allocate_coarray([int(1, kind=8), int(1, kind=8)], [int(2, kind=8)], 4_8, null(),&
         __cac_y__coarray_handle, __cac_y__coarray_data)
    call c_f_pointer(__cac_y__coarray_data, y)
end if
call __module_4_prif_prif_form_team(int(1, kind=8), team)
change_team_block : associate ()
    integer(4) :: __caf_buffer
    integer(4) :: __caf_buffer1
    integer(4) :: __caf_image
    integer(4) :: __caf_image1
    integer(4), pointer :: b
    type(prif_coarray_handle) :: b__coarray_handle
    integer(4), pointer :: z
    type(prif_coarray_handle) :: z__coarray_handle
    call __module_4_prif_prif_change_team(team)
    call __module_4_prif_prif_alias_create(__cac_a__coarray_handle, [int(1, kind=8), int(1, kind=8)], [int(2, kind=8)],&
         0_8, b__coarray_handle)
    b => a
    call __module_4_prif_prif_alias_create(__cac_y__coarray_handle, [int(1, kind=8)], [integer(8) :: ], 0_8,&
         z__coarray_handle)
    z => y
    call __module_4_prif_prif_initial_team_index(b__coarray_handle, [int(1, kind=8), int(1, kind=8)], __caf_image)
    call __module_4_prif_prif_get(__caf_image, b__coarray_handle, 0_8, c_loc(__caf_buffer), 4_8)
    b = __caf_buffer
    call __module_4_prif_prif_initial_team_index(z__coarray_handle, [int(1, kind=8)], __caf_image1)
    call __module_4_prif_prif_get(__caf_image1, z__coarray_handle, 0_8, c_loc(__caf_buffer1), 4_8)
    z = __caf_buffer1
    call __module_4_prif_prif_alias_destroy(b__coarray_handle)
    call __module_4_prif_prif_alias_destroy(z__coarray_handle)
    call __module_4_prif_prif_end_team()
end associate change_team_block
call __module_4_prif_prif_stop(.false.)

contains

subroutine __lfortran_global_init_coarray_teams_05()
    logical(4), save :: __lfortran_global_init_done = .false.
    if (.not. __lfortran_global_init_done) then
        __lfortran_global_init_done = .true.
        call __module_4_prif_prif_init()
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(), __cac_a__coarray_handle,&
         __cac_a__coarray_data)
        call c_f_pointer(__cac_a__coarray_data, a)
    end if
end subroutine __lfortran_global_init_coarray_teams_05

interface
    subroutine __module_4_prif_prif_alias_create(source_handle, alias_lcobounds, alias_ucobounds, data_pointer_offset,&
         alias_handle)
        type(prif_coarray_handle), intent(out) :: alias_handle
        integer(8), dimension(:), intent(in) :: alias_lcobounds
        integer(8), dimension(:), intent(in) :: alias_ucobounds
        integer(8), intent(in) :: data_pointer_offset
        type(prif_coarray_handle), intent(in) :: source_handle
    end subroutine __module_4_prif_prif_alias_create
end interface

interface
    subroutine __module_4_prif_prif_alias_destroy(alias_handle)
        type(prif_coarray_handle), intent(in) :: alias_handle
    end subroutine __module_4_prif_prif_alias_destroy
end interface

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
    subroutine __module_4_prif_prif_change_team(team, stat, errmsg, errmsg_alloc)
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(out), optional :: stat
        type(__module_4_prif_prif_team_type), intent(in) :: team
    end subroutine __module_4_prif_prif_change_team
end interface

interface
    subroutine __module_4_prif_prif_end_team(stat, errmsg, errmsg_alloc)
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_end_team
end interface

interface
    subroutine __module_4_prif_prif_error_stop(quiet, stop_code_int, stop_code_char)
        logical(1), intent(in) :: quiet
        character(len=*, kind=1), intent(in), optional :: stop_code_char
        integer(4), intent(in), optional :: stop_code_int
    end subroutine __module_4_prif_prif_error_stop
end interface

interface
    subroutine __module_4_prif_prif_form_team(team_number, team, new_index, stat, errmsg, errmsg_alloc)
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(in), optional :: new_index
        integer(4), intent(out), optional :: stat
        type(__module_4_prif_prif_team_type), intent(out) :: team
        integer(8), intent(in) :: team_number
    end subroutine __module_4_prif_prif_form_team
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

end program coarray_teams_05
