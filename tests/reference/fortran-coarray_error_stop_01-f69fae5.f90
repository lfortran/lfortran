type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_error_stop_01
implicit none
character(len=32, kind=1) :: arg
integer(4) :: k
character(len=5, kind=1) :: msg
integer(4) :: n
integer(4) :: stat
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
k = 1
msg = "boom"
call get_command_argument(1, arg, stat)
if (stat == 0) then
    read(arg, *, iostat=stat) n
    if (stat == 0) then
        k = n
    end if
end if
if (k == 5) then
    call __module_4_prif_prif_error_stop(.false.)
end if
if (k == 6) then
    call __module_4_prif_prif_error_stop(.false., 7)
end if
if (k == 7) then
    call __module_4_prif_prif_error_stop(.false., stop_code_char="text")
end if
if (k == 8) then
    call __module_4_prif_prif_error_stop(.false., k)
end if
if (k == 9) then
    call __module_4_prif_prif_error_stop(.false., stop_code_char=msg)
end if
if (k == 11) then
    call __module_4_prif_prif_error_stop(.false., int(7_8, kind=4))
end if
if (k == 12) then
    call __module_4_prif_prif_error_stop(.false., int(Int(k, 2), kind=4))
end if
call s(k)
call __module_4_prif_prif_stop(.false.)

contains

subroutine s(n)
    integer(4), intent(in) :: n
    if (n == 10) then
        call __module_4_prif_prif_error_stop(.false., stop_code_char="in a subroutine")
    end if
end subroutine s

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

end program coarray_error_stop_01
