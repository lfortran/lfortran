
type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_atomic_01
use, intrinsic :: iso_fortran_env, only: atomic_int_kind
implicit none
integer(8), pointer, save :: a
integer(4) :: s
integer(8) :: v
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
call lcompilers_prif_atomic_define_int(__cac_a__coarray_handle, [int(1, kind=8)], int(0, kind=8), 5_8)
call lcompilers_prif_atomic_define_int_stat(__cac_a__coarray_handle, [int(1, kind=8)], int(0, kind=8), int(6, kind=8),&
         s)
call lcompilers_prif_atomic_ref_int(__cac_a__coarray_handle, [int(1, kind=8)], int(0, kind=8), v)
call lcompilers_prif_atomic_ref_int_stat(__cac_a__coarray_handle, [int(lcompilers_prif_this_image(), kind=8)], int(0,&
         kind=8), v, s)
print *, v
call __module_4_prif_prif_stop(.false.)

contains

subroutine __lfortran_global_init_coarray_atomic_01()
    logical(4), save :: __lfortran_global_init_done = .false.
    if (.not. __lfortran_global_init_done) then
        __lfortran_global_init_done = .true.
        call __module_4_prif_prif_init()
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 8_8, null(), __cac_a__coarray_handle,&
         __cac_a__coarray_data)
        call c_f_pointer(__cac_a__coarray_data, a)
        a = 0_8
    end if
end subroutine __lfortran_global_init_coarray_atomic_01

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
    subroutine __module_4_prif_prif_atomic_define_int(image_num, coarray_handle, offset, value, stat)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        integer(4), intent(in) :: image_num
        integer(8), intent(in) :: offset
        integer(4), intent(out), optional :: stat
        integer(8), intent(in) :: value
    end subroutine __module_4_prif_prif_atomic_define_int
end interface

interface
    subroutine __module_4_prif_prif_atomic_ref_int(image_num, coarray_handle, offset, value, stat)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        integer(4), intent(in) :: image_num
        integer(8), intent(in) :: offset
        integer(4), intent(out), optional :: stat
        integer(8), intent(out) :: value
    end subroutine __module_4_prif_prif_atomic_ref_int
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

subroutine lcompilers_prif_atomic_define_int(coarray_handle, sub, offset, value)
    type(prif_coarray_handle), intent(in) :: coarray_handle
    integer(4) :: image_num
    integer(8), intent(in), value :: offset
    integer(8), dimension(:), intent(in), value :: sub
    integer(8), intent(in), value :: value
    call __module_4_prif_prif_initial_team_index(coarray_handle, sub, image_num)
    call __module_4_prif_prif_atomic_define_int(image_num, coarray_handle, offset, value)
end subroutine lcompilers_prif_atomic_define_int

subroutine lcompilers_prif_atomic_define_int_stat(coarray_handle, sub, offset, value, stat)
    type(prif_coarray_handle), intent(in) :: coarray_handle
    integer(4) :: image_num
    integer(8), intent(in), value :: offset
    integer(4), intent(out) :: stat
    integer(8), dimension(:), intent(in), value :: sub
    integer(8), intent(in), value :: value
    call __module_4_prif_prif_initial_team_index(coarray_handle, sub, image_num)
    call __module_4_prif_prif_atomic_define_int(image_num, coarray_handle, offset, value, stat)
end subroutine lcompilers_prif_atomic_define_int_stat

subroutine lcompilers_prif_atomic_ref_int(coarray_handle, sub, offset, value)
    type(prif_coarray_handle), intent(in) :: coarray_handle
    integer(4) :: image_num
    integer(8), intent(in), value :: offset
    integer(8), dimension(:), intent(in), value :: sub
    integer(8), intent(out) :: value
    call __module_4_prif_prif_initial_team_index(coarray_handle, sub, image_num)
    call __module_4_prif_prif_atomic_ref_int(image_num, coarray_handle, offset, value)
end subroutine lcompilers_prif_atomic_ref_int

subroutine lcompilers_prif_atomic_ref_int_stat(coarray_handle, sub, offset, value, stat)
    type(prif_coarray_handle), intent(in) :: coarray_handle
    integer(4) :: image_num
    integer(8), intent(in), value :: offset
    integer(4), intent(out) :: stat
    integer(8), dimension(:), intent(in), value :: sub
    integer(8), intent(out) :: value
    call __module_4_prif_prif_initial_team_index(coarray_handle, sub, image_num)
    call __module_4_prif_prif_atomic_ref_int(image_num, coarray_handle, offset, value, stat)
end subroutine lcompilers_prif_atomic_ref_int_stat

integer(4) function lcompilers_prif_this_image()
    call __module_4_prif_prif_this_image_no_coarray(this_image=lcompilers_prif_this_image)
end function lcompilers_prif_this_image

interface
    subroutine prif_coarray_cleanup_interface(handle) bind(c)
        type(prif_coarray_handle), intent(in), value :: handle
    end subroutine prif_coarray_cleanup_interface
end interface

end program coarray_atomic_01
