
type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_image_queries_02
implicit none
integer(4), pointer :: a
integer(4), pointer :: b
integer(4), dimension(1) :: c
integer(4), dimension(2) :: d
type(__module_4_prif_prif_team_type) :: t
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
c = lcompilers_prif_this_image_coarray_corank1_k4(__cac_a__coarray_handle)
d = lcompilers_prif_this_image_coarray_corank2_k4(__cac_b__coarray_handle)
print *, lcompilers_prif_this_image_with_dim_k4(__cac_a__coarray_handle, 1),&
         lcompilers_prif_this_image_with_dim_k4(__cac_b__coarray_handle, 2)
t = lcompilers_prif_get_team()
c = lcompilers_prif_this_image_coarray_with_team_corank1_k4(__cac_a__coarray_handle, t)
d = lcompilers_prif_this_image_coarray_with_team_corank2_k4(__cac_b__coarray_handle, t)
print *, lcompilers_prif_this_image_with_dim_with_team_k4(__cac_b__coarray_handle, 1, t)
call __module_4_prif_prif_stop(.false.)

contains

subroutine __lfortran_global_init_coarray_image_queries_02()
    logical(4), save :: __lfortran_global_init_done = .false.
    if (.not. __lfortran_global_init_done) then
        __lfortran_global_init_done = .true.
        call __module_4_prif_prif_init()
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(), __cac_a__coarray_handle,&
         __cac_a__coarray_data)
        call c_f_pointer(__cac_a__coarray_data, a)
        call __module_4_prif_prif_allocate_coarray([int(1, kind=8), 1_8], [int(2, kind=8)], 4_8, null(),&
         __cac_b__coarray_handle, __cac_b__coarray_data)
        call c_f_pointer(__cac_b__coarray_data, b)
    end if
end subroutine __lfortran_global_init_coarray_image_queries_02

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
    subroutine __module_4_prif_prif_this_image_no_coarray(team, this_image)
        type(__module_4_prif_prif_team_type), intent(in), optional :: team
        integer(4), intent(out) :: this_image
    end subroutine __module_4_prif_prif_this_image_no_coarray
end interface

interface
    subroutine __module_4_prif_prif_this_image_with_coarray(coarray_handle, team, cosubscripts)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        integer(8), dimension(:), intent(out) :: cosubscripts
        type(__module_4_prif_prif_team_type), intent(in), optional :: team
    end subroutine __module_4_prif_prif_this_image_with_coarray
end interface

interface
    subroutine __module_4_prif_prif_this_image_with_dim(coarray_handle, dim, team, cosubscript)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        integer(8), intent(out) :: cosubscript
        integer(4), intent(in) :: dim
        type(__module_4_prif_prif_team_type), intent(in), optional :: team
    end subroutine __module_4_prif_prif_this_image_with_dim
end interface

type(__module_4_prif_prif_team_type) function lcompilers_prif_get_team()
    call __module_4_prif_prif_get_team(team=lcompilers_prif_get_team)
end function lcompilers_prif_get_team

function lcompilers_prif_this_image_coarray_corank1_k4(coarray_handle) result(result)
    type(prif_coarray_handle), intent(in) :: coarray_handle
    integer(8), dimension(int(1, kind=8):(int(1, kind=8))+(int(1, kind=8))-1) :: cosubscripts
    integer(4), dimension(1), value :: result
    call __module_4_prif_prif_this_image_with_coarray(coarray_handle, cosubscripts=cosubscripts)
    result = int(cosubscripts, kind=4)
end function lcompilers_prif_this_image_coarray_corank1_k4

function lcompilers_prif_this_image_coarray_corank2_k4(coarray_handle) result(result)
    type(prif_coarray_handle), intent(in) :: coarray_handle
    integer(8), dimension(int(1, kind=8):(int(1, kind=8))+(int(2, kind=8))-1) :: cosubscripts
    integer(4), dimension(2), value :: result
    call __module_4_prif_prif_this_image_with_coarray(coarray_handle, cosubscripts=cosubscripts)
    result = int(cosubscripts, kind=4)
end function lcompilers_prif_this_image_coarray_corank2_k4

function lcompilers_prif_this_image_coarray_with_team_corank1_k4(coarray_handle, team) result(result)
    type(prif_coarray_handle), intent(in) :: coarray_handle
    integer(8), dimension(int(1, kind=8):(int(1, kind=8))+(int(1, kind=8))-1) :: cosubscripts
    integer(4), dimension(1), value :: result
    type(__module_4_prif_prif_team_type), intent(in) :: team
    call __module_4_prif_prif_this_image_with_coarray(coarray_handle, team, cosubscripts)
    result = int(cosubscripts, kind=4)
end function lcompilers_prif_this_image_coarray_with_team_corank1_k4

function lcompilers_prif_this_image_coarray_with_team_corank2_k4(coarray_handle, team) result(result)
    type(prif_coarray_handle), intent(in) :: coarray_handle
    integer(8), dimension(int(1, kind=8):(int(1, kind=8))+(int(2, kind=8))-1) :: cosubscripts
    integer(4), dimension(2), value :: result
    type(__module_4_prif_prif_team_type), intent(in) :: team
    call __module_4_prif_prif_this_image_with_coarray(coarray_handle, team, cosubscripts)
    result = int(cosubscripts, kind=4)
end function lcompilers_prif_this_image_coarray_with_team_corank2_k4

integer(4) function lcompilers_prif_this_image_with_dim_k4(coarray_ptr, dim_val)
    type(prif_coarray_handle), intent(in) :: coarray_ptr
    integer(4), intent(in), value :: dim_val
    integer(8) :: sub_res
    call __module_4_prif_prif_this_image_with_dim(coarray_ptr, dim_val, cosubscript=sub_res)
    lcompilers_prif_this_image_with_dim_k4 = int(sub_res, kind=4)
end function lcompilers_prif_this_image_with_dim_k4

integer(4) function lcompilers_prif_this_image_with_dim_with_team_k4(coarray_ptr, dim_val, team)
    type(prif_coarray_handle), intent(in) :: coarray_ptr
    integer(4), intent(in), value :: dim_val
    integer(8) :: sub_res
    type(__module_4_prif_prif_team_type), intent(in) :: team
    call __module_4_prif_prif_this_image_with_dim(coarray_ptr, dim_val, team, sub_res)
    lcompilers_prif_this_image_with_dim_with_team_k4 = int(sub_res, kind=4)
end function lcompilers_prif_this_image_with_dim_with_team_k4

interface
    subroutine prif_coarray_cleanup_interface(handle) bind(c)
        type(prif_coarray_handle), intent(in), value :: handle
    end subroutine prif_coarray_cleanup_interface
end interface

end program coarray_image_queries_02
