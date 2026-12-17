type :: __module_prif_prif_dummy_team_descriptor
end type __module_prif_prif_dummy_team_descriptor

type :: __module_prif_prif_team_type
    type(__module_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle


program coarray_collectives_02
implicit none
character(len=20, kind=1) :: msg
real(4), dimension(3) :: r
integer(4) :: stat
integer(4) :: stat1
integer(4) :: val
call __module_prif_prif_init(stat1)
call __module_prif_prif_sync_all()
val = lcompilers_prif_this_image()
r = 1.00000000e+00
call __module_prif_prif_co_sum(val, stat=stat)
call __module_prif_prif_co_sum(r, errmsg=msg)
call __module_prif_prif_co_max(val, stat=stat, errmsg=msg)
call __module_prif_prif_co_min(val, 1, errmsg=msg)
call __module_prif_prif_co_min(val, 1, stat)
call __module_prif_prif_co_broadcast(val, 1, errmsg=msg)
call __module_prif_prif_co_broadcast(val, 1, stat, msg)
call __module_prif_prif_stop(.false.)

contains

interface
    subroutine __module_prif_prif_co_broadcast(a, source_image, stat, errmsg, errmsg_alloc)
        type(*), dimension(..), intent(inout), target :: a
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(in) :: source_image
        integer(4), intent(out), optional :: stat
    end subroutine __module_prif_prif_co_broadcast
end interface

interface
    subroutine __module_prif_prif_co_max(a, result_image, stat, errmsg, errmsg_alloc)
        type(*), dimension(..), intent(inout), target :: a
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(in), optional :: result_image
        integer(4), intent(out), optional :: stat
    end subroutine __module_prif_prif_co_max
end interface

interface
    subroutine __module_prif_prif_co_min(a, result_image, stat, errmsg, errmsg_alloc)
        type(*), dimension(..), intent(inout), target :: a
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(in), optional :: result_image
        integer(4), intent(out), optional :: stat
    end subroutine __module_prif_prif_co_min
end interface

interface
    subroutine __module_prif_prif_co_sum(a, result_image, stat, errmsg, errmsg_alloc)
        type(*), dimension(..), intent(inout), target :: a
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(in), optional :: result_image
        integer(4), intent(out), optional :: stat
    end subroutine __module_prif_prif_co_sum
end interface

interface
    subroutine __module_prif_prif_init(stat)
        integer(4), intent(out) :: stat
    end subroutine __module_prif_prif_init
end interface

interface
    subroutine __module_prif_prif_stop(quiet, stop_code_int, stop_code_char)
        logical(1), intent(in) :: quiet
        character(len=*, kind=1), intent(in), optional :: stop_code_char
        integer(4), intent(in), optional :: stop_code_int
    end subroutine __module_prif_prif_stop
end interface

interface
    subroutine __module_prif_prif_sync_all(stat, errmsg, errmsg_alloc)
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(out), optional :: stat
    end subroutine __module_prif_prif_sync_all
end interface

interface
    subroutine __module_prif_prif_this_image_no_coarray(team, this_image)
        type(__module_prif_prif_team_type), intent(in), optional :: team
        integer(4), intent(out) :: this_image
    end subroutine __module_prif_prif_this_image_no_coarray
end interface

integer(4) function lcompilers_prif_this_image()
    call __module_prif_prif_this_image_no_coarray(this_image=lcompilers_prif_this_image)
end function lcompilers_prif_this_image

end program coarray_collectives_02
