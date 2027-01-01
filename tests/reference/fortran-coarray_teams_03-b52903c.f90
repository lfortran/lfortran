
type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_teams_03
implicit none
integer(4), dimension(4) :: expected_image
type(__module_4_prif_prif_team_type) :: initial
integer(4) :: old_image
type(__module_4_prif_prif_team_type) :: team
integer(4) :: team_num
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
expected_image = [1, 2, 1, 2]
old_image = lcompilers_prif_this_image()
team_num = (old_image - 1)/2 + 1
initial = lcompilers_prif_get_team()
call __module_4_prif_prif_sync_team(initial)
call __module_4_prif_prif_sync_team(lcompilers_prif_get_team())
call __module_4_prif_prif_form_team(int(team_num, kind=8), team)
call __module_4_prif_prif_change_team(team)
if (int(lcompilers_prif_team_number(), kind=4) /= team_num) then
    call __module_4_prif_prif_error_stop(.false., stop_code_char="incorrect team number")
end if
if (int(lcompilers_prif_team_number_with_team(team), kind=4) /= team_num) then
    call __module_4_prif_prif_error_stop(.false., stop_code_char="incorrect team number of team")
end if
if (lcompilers_prif_this_image() /= expected_image(old_image)) then
    call __module_4_prif_prif_error_stop(.false., stop_code_char="incorrect image index")
end if
if (lcompilers_prif_this_image() >= 1) then
    go to 100000
end if
call __module_4_prif_prif_error_stop(.false., stop_code_char="exit teams did not leave the construct")
100000 continue
call __module_4_prif_prif_end_team()
call __module_4_prif_prif_stop(.false.)

contains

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
    subroutine __module_4_prif_prif_get_team(level, team)
        integer(4), intent(in), optional :: level
        type(__module_4_prif_prif_team_type), intent(out) :: team
    end subroutine __module_4_prif_prif_get_team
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
    subroutine __module_4_prif_prif_sync_team(team, stat, errmsg, errmsg_alloc)
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(out), optional :: stat
        type(__module_4_prif_prif_team_type), intent(in) :: team
    end subroutine __module_4_prif_prif_sync_team
end interface

interface
    subroutine __module_4_prif_prif_team_number(team, team_number)
        type(__module_4_prif_prif_team_type), intent(in), optional :: team
        integer(8), intent(out) :: team_number
    end subroutine __module_4_prif_prif_team_number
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

integer(8) function lcompilers_prif_team_number()
    call __module_4_prif_prif_team_number(team_number=lcompilers_prif_team_number)
end function lcompilers_prif_team_number

integer(8) function lcompilers_prif_team_number_with_team(query_arg)
    type(__module_4_prif_prif_team_type), intent(in) :: query_arg
    call __module_4_prif_prif_team_number(query_arg, lcompilers_prif_team_number_with_team)
end function lcompilers_prif_team_number_with_team

integer(4) function lcompilers_prif_this_image()
    call __module_4_prif_prif_this_image_no_coarray(this_image=lcompilers_prif_this_image)
end function lcompilers_prif_this_image

end program coarray_teams_03
