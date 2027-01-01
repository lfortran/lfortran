module coarray_saved_mod
implicit none
logical(4), save :: __lfortran_global_init_coarray_saved_mod_done = .false.
integer(4), pointer :: w
integer(4), dimension(:), pointer :: x
integer(4), pointer, save :: y
integer(4), dimension(:), pointer, save :: z

contains

subroutine __lfortran_global_init_coarray_saved_mod()
    if (.not. __lfortran_global_init_coarray_saved_mod_done) then
        __lfortran_global_init_coarray_saved_mod_done = .true.
        call __module_4_prif_prif_init()
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(),&
         __module_17_coarray_saved_mod_w__coarray_handle, __module_17_coarray_saved_mod_w__coarray_data)
        call c_f_pointer(__module_17_coarray_saved_mod_w__coarray_data, w)
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8*int(10, kind=8), null(),&
         __module_17_coarray_saved_mod_x__coarray_handle, __module_17_coarray_saved_mod_x__coarray_data)
        call c_f_pointer(__module_17_coarray_saved_mod_x__coarray_data, x, [10], [1])
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(),&
         __module_17_coarray_saved_mod_y__coarray_handle, __module_17_coarray_saved_mod_y__coarray_data)
        call c_f_pointer(__module_17_coarray_saved_mod_y__coarray_data, y)
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8*int(10, kind=8), null(),&
         __module_17_coarray_saved_mod_z__coarray_handle, __module_17_coarray_saved_mod_z__coarray_data)
        call c_f_pointer(__module_17_coarray_saved_mod_z__coarray_data, z, [10], [1])
    end if
end subroutine __lfortran_global_init_coarray_saved_mod

subroutine mod_sub()
end subroutine mod_sub

end module coarray_saved_mod

type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_saved_01
use coarray_saved_mod, only: mod_sub
use coarray_saved_mod, only: w
use coarray_saved_mod, only: x
use coarray_saved_mod, only: y
use coarray_saved_mod, only: z
implicit none
integer(4), pointer, save :: a
integer(4), dimension(:), pointer, save :: b
integer(4), pointer :: c
integer(4), dimension(:), pointer :: d
call __lfortran_global_init_coarray_saved_01()
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
call mod_sub()
call coarray_saved_sub()
call __module_4_prif_prif_stop(.false.)

contains

subroutine __lfortran_global_init_coarray_saved_01()
    use coarray_saved_mod, only: __lfortran_global_init_coarray_saved_mod
    logical(4), save :: __lfortran_global_init_done = .false.
    if (.not. __lfortran_global_init_done) then
        __lfortran_global_init_done = .true.
        call __lfortran_global_init_coarray_saved_mod()
        call __module_4_prif_prif_init()
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(), __cac_a__coarray_handle,&
         __cac_a__coarray_data)
        call c_f_pointer(__cac_a__coarray_data, a)
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8*int(10, kind=8), null(),&
         __cac_b__coarray_handle, __cac_b__coarray_data)
        call c_f_pointer(__cac_b__coarray_data, b, [10], [1])
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(), __cac_c__coarray_handle,&
         __cac_c__coarray_data)
        call c_f_pointer(__cac_c__coarray_data, c)
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8*int(10, kind=8), null(),&
         __cac_d__coarray_handle, __cac_d__coarray_data)
        call c_f_pointer(__cac_d__coarray_data, d, [10], [1])
    end if
end subroutine __lfortran_global_init_coarray_saved_01

subroutine __lfortran_coarray_init_coarray_saved_sub()
    call __module_4_prif_prif_init()
    call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(), __cac_w__coarray_handle,&
         __cac_w__coarray_data)
    call c_f_pointer(__cac_w__coarray_data, __cac_w__coarray_ptr)
    call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8*int(10, kind=8), null(),&
         __cac_x__coarray_handle, __cac_x__coarray_data)
    call c_f_pointer(__cac_x__coarray_data, __cac_x__coarray_ptr, [10], [1])
end subroutine __lfortran_coarray_init_coarray_saved_sub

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

subroutine coarray_saved_sub()
end subroutine coarray_saved_sub

interface
    subroutine prif_coarray_cleanup_interface(handle) bind(c)
        type(prif_coarray_handle), intent(in), value :: handle
    end subroutine prif_coarray_cleanup_interface
end interface

end program coarray_saved_01
