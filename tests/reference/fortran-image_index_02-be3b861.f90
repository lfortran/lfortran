
type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program image_index_02
implicit none
integer(4) :: n
integer(8) :: n8
type(__module_4_prif_prif_team_type) :: t
integer(4), pointer :: x
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
t = lcompilers_prif_get_team()
n = 1
n8 = int(1, kind=8)
if (lcompilers_prif_image_index_with_team(__cac_x__coarray_handle, int([1, 1], kind=8), t) /= 1) then
    call __module_4_prif_prif_error_stop(.false.)
end if
if (lcompilers_prif_image_index_with_team_number(__cac_x__coarray_handle, int([1, 1], kind=8), int(n,&
         kind=8)) /= 1) then
    call __module_4_prif_prif_error_stop(.false.)
end if
if (lcompilers_prif_image_index_with_team_number(__cac_x__coarray_handle, int([1, 1], kind=8), n8) /= 1) then
    call __module_4_prif_prif_error_stop(.false.)
end if
call __module_4_prif_prif_stop(.false.)

contains

subroutine __lfortran_global_init_image_index_02()
    logical(4), save :: __lfortran_global_init_done = .false.
    if (.not. __lfortran_global_init_done) then
        __lfortran_global_init_done = .true.
        call __module_4_prif_prif_init()
        call __module_4_prif_prif_allocate_coarray([int(1, kind=8), 1_8], [int(2, kind=8)], 4_8, null(),&
         __cac_x__coarray_handle, __cac_x__coarray_data)
        call c_f_pointer(__cac_x__coarray_data, x)
    end if
end subroutine __lfortran_global_init_image_index_02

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
    subroutine __module_4_prif_prif_error_stop(quiet, stop_code_int, stop_code_char)
        logical(1), intent(in) :: quiet
        character(len=*, kind=1), intent(in), optional :: stop_code_char
        integer(4), intent(in), optional :: stop_code_int
    end subroutine __module_4_prif_prif_error_stop
end interface

interface
    subroutine __module_4_prif_prif_get_team(level, team)
        integer(4), intent(in), optional :: level
        type(__module_4_prif_prif_team_type), intent(out) :: team
    end subroutine __module_4_prif_prif_get_team
end interface

interface
    subroutine __module_4_prif_prif_image_index_with_team(coarray_handle, sub, team, image_index)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        integer(4), intent(out) :: image_index
        integer(8), dimension(:), intent(in) :: sub
        type(__module_4_prif_prif_team_type), intent(in) :: team
    end subroutine __module_4_prif_prif_image_index_with_team
end interface

interface
    subroutine __module_4_prif_prif_image_index_with_team_number(coarray_handle, sub, team_number, image_index)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        integer(4), intent(out) :: image_index
        integer(8), dimension(:), intent(in) :: sub
        integer(8), intent(in) :: team_number
    end subroutine __module_4_prif_prif_image_index_with_team_number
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

type(__module_4_prif_prif_team_type) function lcompilers_prif_get_team()
    call __module_4_prif_prif_get_team(team=lcompilers_prif_get_team)
end function lcompilers_prif_get_team

integer(4) function lcompilers_prif_image_index_with_team(coarray_handle, sub, team)
    type(prif_coarray_handle), intent(in) :: coarray_handle
    integer(8), dimension(:), intent(in) :: sub
    type(__module_4_prif_prif_team_type), intent(in) :: team
    call __module_4_prif_prif_image_index_with_team(coarray_handle, sub, team, lcompilers_prif_image_index_with_team)
end function lcompilers_prif_image_index_with_team

integer(4) function lcompilers_prif_image_index_with_team_number(coarray_handle, sub, team_number)
    type(prif_coarray_handle), intent(in) :: coarray_handle
    integer(8), dimension(:), intent(in) :: sub
    integer(8), intent(in) :: team_number
    call __module_4_prif_prif_image_index_with_team_number(coarray_handle, sub, team_number,&
         lcompilers_prif_image_index_with_team_number)
end function lcompilers_prif_image_index_with_team_number

interface
    subroutine prif_coarray_cleanup_interface(handle) bind(c)
        type(prif_coarray_handle), intent(in), value :: handle
    end subroutine prif_coarray_cleanup_interface
end interface

end program image_index_02
