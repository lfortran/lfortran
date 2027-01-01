module coarrays_26_m
implicit none
logical(4), save :: __lfortran_global_init_coarrays_26_m_done = .false.
integer(4), pointer :: x

contains

subroutine __lfortran_global_init_coarrays_26_m()
    if (.not. __lfortran_global_init_coarrays_26_m_done) then
        __lfortran_global_init_coarrays_26_m_done = .true.
        call __module_4_prif_prif_init()
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(),&
         __module_13_coarrays_26_m_x__coarray_handle, __module_13_coarrays_26_m_x__coarray_data)
        call c_f_pointer(__module_13_coarrays_26_m_x__coarray_data, x)
    end if
end subroutine __lfortran_global_init_coarrays_26_m

end module coarrays_26_m

module coarrays_26_m2
implicit none
logical(4), save :: __lfortran_global_init_coarrays_26_m2_done = .false.
integer(4), pointer :: x

contains

subroutine __lfortran_global_init_coarrays_26_m2()
    if (.not. __lfortran_global_init_coarrays_26_m2_done) then
        __lfortran_global_init_coarrays_26_m2_done = .true.
        call __module_4_prif_prif_init()
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(),&
         __module_14_coarrays_26_m2_x__coarray_handle, __module_14_coarrays_26_m2_x__coarray_data)
        call c_f_pointer(__module_14_coarrays_26_m2_x__coarray_data, x)
    end if
end subroutine __lfortran_global_init_coarrays_26_m2

end module coarrays_26_m2

module coarrays_26_m3
implicit none
logical(4), save :: __lfortran_global_init_coarrays_26_m3_done = .false.
integer(4), pointer :: x

contains

subroutine __lfortran_global_init_coarrays_26_m3()
    if (.not. __lfortran_global_init_coarrays_26_m3_done) then
        __lfortran_global_init_coarrays_26_m3_done = .true.
        call __module_4_prif_prif_init()
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(),&
         __module_14_coarrays_26_m3_x__coarray_handle, __module_14_coarrays_26_m3_x__coarray_data)
        call c_f_pointer(__module_14_coarrays_26_m3_x__coarray_data, x)
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(),&
         __module_14_coarrays_26_m3_coarrays_26_mod_sub_x__coarray_handle,&
         __module_14_coarrays_26_m3_coarrays_26_mod_sub_x__coarray_data)
        call c_f_pointer(__module_14_coarrays_26_m3_coarrays_26_mod_sub_x__coarray_data, __module_14_coarrays_26_m3_coarrays_26_mod_sub_x__coarray_ptr)
        __module_14_coarrays_26_m3_coarrays_26_mod_sub_x__coarray_ptr = 10
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(),&
         __module_14_coarrays_26_m3_coarrays_26_mod_sub_coarrays_26_mod_inner_x__coarray_handle,&
         __module_14_coarrays_26_m3_coarrays_26_mod_sub_coarrays_26_mod_inner_x__coarray_data)
        call c_f_pointer(__module_14_coarrays_26_m3_coarrays_26_mod_sub_coarrays_26_mod_inner_x__coarray_data, __module_14_coarrays_26_m3_coarrays_26_mod_sub_coarrays_26_mod_inner_x__coarray_ptr)
        __module_14_coarrays_26_m3_coarrays_26_mod_sub_coarrays_26_mod_inner_x__coarray_ptr = 20
    end if
end subroutine __lfortran_global_init_coarrays_26_m3

subroutine coarrays_26_mod_sub()
    __module_14_coarrays_26_m3_coarrays_26_mod_sub_x__coarray_ptr = __module_14_coarrays_26_m3_coarrays_26_mod_sub_x__co&
        array_ptr + 1
    call coarrays_26_mod_inner()
    if (__module_14_coarrays_26_m3_coarrays_26_mod_sub_x__coarray_ptr /= 11) then
        call __module_4_prif_prif_error_stop(.false., stop_code_char="Incorrect module procedure SAVE coarray value")
    end if
    call coarrays_26_mod_host()
    if (__module_14_coarrays_26_m3_coarrays_26_mod_sub_x__coarray_ptr /= 12) then
        call __module_4_prif_prif_error_stop(.false., stop_code_char="Incorrect module procedure SAVE coarray value")
    end if
    contains
    subroutine coarrays_26_mod_host()
        __module_14_coarrays_26_m3_coarrays_26_mod_sub_x__coarray_ptr = __module_14_coarrays_26_m3_coarrays_26_mod_sub_x&
        __coarray_ptr + 1
    end subroutine coarrays_26_mod_host

    subroutine coarrays_26_mod_inner()
        __module_14_coarrays_26_m3_coarrays_26_mod_sub_coarrays_26_mod_inner_x__coarray_ptr = __module_14_coarrays_26_m3&
        _coarrays_26_mod_sub_coarrays_26_mod_inner_x__coarray_ptr + 1
        if (__module_14_coarrays_26_m3_coarrays_26_mod_sub_coarrays_26_mod_inner_x__coarray_ptr /= 21) then
            call __module_4_prif_prif_error_stop(.false., stop_code_char="Incorrect module internal SAVE coarray value")
        end if
    end subroutine coarrays_26_mod_inner

end subroutine coarrays_26_mod_sub

end module coarrays_26_m3

type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarrays_26
use coarrays_26_m3, only: coarrays_26_mod_sub
use coarrays_26_m, only: module_x => x
use coarrays_26_m2, only: module_x2 => x
use coarrays_26_m3, only: module_x3 => x
implicit none
integer(4), pointer :: x
integer(4), save :: x__coarray_ptr = 7
call __lfortran_global_init_coarrays_26()
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
module_x = lcompilers_prif_this_image()
module_x2 = lcompilers_prif_this_image() + 1
module_x3 = lcompilers_prif_this_image() + 2
x = lcompilers_prif_this_image()*10
call coarrays_26_sub()
call coarrays_26_mod_sub()
call coarrays_26_prog_inner()
call __module_4_prif_prif_sync_all()
if (x /= lcompilers_prif_this_image()*10) then
    call __module_4_prif_prif_error_stop(.false., stop_code_char="Incorrect program coarray value")
end if
if (x__coarray_ptr /= 7) then
    call __module_4_prif_prif_error_stop(.false., stop_code_char="Incorrect program variable value")
end if
if (module_x /= lcompilers_prif_this_image()) then
    call __module_4_prif_prif_error_stop(.false., stop_code_char="Incorrect module coarray value in module m")
end if
if (module_x2 /= lcompilers_prif_this_image() + 1) then
    call __module_4_prif_prif_error_stop(.false., stop_code_char="Incorrect module coarray value in module m2")
end if
if (module_x3 /= lcompilers_prif_this_image() + 2) then
    call __module_4_prif_prif_error_stop(.false., stop_code_char="Incorrect module coarray value in module m3")
end if
call __module_4_prif_prif_stop(.false.)

contains

subroutine __lfortran_global_init_coarrays_26()
    use coarrays_26_m, only: __lfortran_global_init_coarrays_26_m
    use coarrays_26_m2, only: __lfortran_global_init_coarrays_26_m2
    use coarrays_26_m3, only: __lfortran_global_init_coarrays_26_m3
    logical(4), save :: __lfortran_global_init_done = .false.
    if (.not. __lfortran_global_init_done) then
        __lfortran_global_init_done = .true.
        call __lfortran_global_init_coarrays_26_m()
        call __lfortran_global_init_coarrays_26_m2()
        call __lfortran_global_init_coarrays_26_m3()
        call __module_4_prif_prif_init()
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(), __cac_x__coarray_handle,&
         __cac_x__coarray_data)
        call c_f_pointer(__cac_x__coarray_data, x)
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(), __cac_x__coarray_handle1,&
         __cac_x__coarray_data1)
        call c_f_pointer(__cac_x__coarray_data1, __cac_x__coarray_ptr)
        __cac_x__coarray_ptr = 40
    end if
end subroutine __lfortran_global_init_coarrays_26

subroutine coarrays_26_prog_inner()
    __cac_x__coarray_ptr = __cac_x__coarray_ptr + 1
    if (__cac_x__coarray_ptr /= 41) then
        call __module_4_prif_prif_error_stop(.false., stop_code_char="Incorrect program internal SAVE coarray value")
    end if
end subroutine coarrays_26_prog_inner

subroutine __lfortran_coarray_init_coarrays_26_inner_coarrays_26_sub_coarrays_26_sub2()
    call __module_4_prif_prif_init()
    call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(), __cac_x__coarray_handle2,&
         __cac_x__coarray_data2)
    call c_f_pointer(__cac_x__coarray_data2, __cac_x__coarray_ptr1)
    call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(), __cac_x__coarray_handle3,&
         __cac_x__coarray_data3)
    call c_f_pointer(__cac_x__coarray_data3, __cac_x__coarray_ptr2)
    __cac_x__coarray_ptr2 = 30
    call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(), __cac_x__coarray_handle4,&
         __cac_x__coarray_data4)
    call c_f_pointer(__cac_x__coarray_data4, __cac_x__coarray_ptr3)
end subroutine __lfortran_coarray_init_coarrays_26_inner_coarrays_26_sub_coarrays_26_sub2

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

subroutine coarrays_26_sub()
    integer(4) :: x__coarray_data
    integer(4) :: x__coarray_handle
    integer(4) :: x__coarray_ptr
    x__coarray_ptr = -1
    x__coarray_handle = -2
    x__coarray_data = -3
    __cac_x__coarray_ptr1 = lcompilers_prif_this_image() + 100
    call coarrays_26_sub2()
    call coarrays_26_inner()
    call coarrays_26_host()
    if (__cac_x__coarray_ptr1 /= lcompilers_prif_this_image() + 101) then
        call __module_4_prif_prif_error_stop(.false., stop_code_char="Incorrect SAVE coarray value")
    end if
    if (x__coarray_ptr /= (-1) .or. x__coarray_handle /= (-2) .or. x__coarray_data /= (-3)) then
        call __module_4_prif_prif_error_stop(.false., stop_code_char="Incorrect local variable value")
    end if
    contains
    subroutine coarrays_26_host()
        __cac_x__coarray_ptr1 = __cac_x__coarray_ptr1 + 1
    end subroutine coarrays_26_host

    subroutine coarrays_26_inner()
        __cac_x__coarray_ptr2 = __cac_x__coarray_ptr2 + 1
        if (__cac_x__coarray_ptr2 /= 31) then
            call __module_4_prif_prif_error_stop(.false.,&
         stop_code_char="Incorrect external internal SAVE coarray value")
        end if
    end subroutine coarrays_26_inner

end subroutine coarrays_26_sub

subroutine coarrays_26_sub2()
    __cac_x__coarray_ptr3 = lcompilers_prif_this_image() + 1000
    if (__cac_x__coarray_ptr3 /= lcompilers_prif_this_image() + 1000) then
        call __module_4_prif_prif_error_stop(.false., stop_code_char="Incorrect SAVE coarray value")
    end if
end subroutine coarrays_26_sub2

integer(4) function lcompilers_prif_this_image()
    call __module_4_prif_prif_this_image_no_coarray(this_image=lcompilers_prif_this_image)
end function lcompilers_prif_this_image

interface
    subroutine prif_coarray_cleanup_interface(handle) bind(c)
        type(prif_coarray_handle), intent(in), value :: handle
    end subroutine prif_coarray_cleanup_interface
end interface

end program coarrays_26
