
type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_team_number_01
implicit none
type(__module_4_prif_prif_team_type) :: team
integer(4) :: tn_current
integer(4) :: tn_initial
integer(4) :: tn_team
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
tn_initial = int(lcompilers_prif_team_number(), kind=4)
call __module_4_prif_prif_form_team(int(Mod(lcompilers_prif_this_image() - 1, 2) + 1, kind=8), team)
call __module_4_prif_prif_change_team(team)
tn_current = int(lcompilers_prif_team_number(), kind=4)
tn_team = int(lcompilers_prif_team_number_with_team(team), kind=4)
call __module_4_prif_prif_end_team()
print *, tn_initial, tn_current, tn_team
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

end program coarray_team_number_01
