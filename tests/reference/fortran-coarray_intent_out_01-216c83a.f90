module coarray_intent_out_01_m
implicit none
type :: fin
    integer(4) :: k
end type fin

contains

subroutine finalize(x)
    type(fin), intent(inout) :: x
    x%k = 0
end subroutine finalize

subroutine set_fin(v)
    type(fin), intent(out) :: v
    v%k = 7
end subroutine set_fin

end module coarray_intent_out_01_m

type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_intent_out_01
use coarray_intent_out_01_m, only: fin
use coarray_intent_out_01_m, only: finalize
use coarray_intent_out_01_m, only: set_fin
implicit none
type :: init
    integer(4) :: k = 7
    integer(4) :: l
end type init
integer(4) :: __caf_buffer
integer(4), dimension(:), allocatable :: __caf_buffer1
real(4) :: __caf_buffer2
integer(4) :: __caf_buffer3
character(len=4, kind=1) :: __caf_buffer4
character(len=4, kind=1) :: __caf_buffer5
type(init) :: __caf_buffer6
integer(4) :: __caf_buffer7
integer(4), dimension(:), allocatable :: __caf_buffer8
type(fin) :: __caf_buffer9
integer(4) :: __caf_image
integer(4) :: __caf_image1
integer(4) :: __caf_image2
integer(4) :: __caf_image3
integer(4) :: __caf_image4
integer(4) :: __caf_image5
integer(4) :: __caf_image6
integer(4) :: __caf_image7
integer(4) :: __caf_image8
integer(4) :: __caf_image9
integer(4) :: __caf_result
integer(8) :: __caf_subscript
integer(8) :: __caf_subscript1
integer(8) :: __caf_subscript2
integer(8) :: __caf_subscript3
integer(4), dimension(:), pointer :: a
integer(4) :: i
real(4), pointer :: r
character(len=4, kind=1), pointer :: s
type(init), pointer :: t
type(fin), pointer :: u
integer(4), pointer :: x
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
call __module_4_prif_prif_initial_team_index(__cac_x__coarray_handle, [int(1, kind=8)], __caf_image)
call set(__caf_buffer)
call __module_4_prif_prif_put(__caf_image, __cac_x__coarray_handle, 0_8, c_loc(__caf_buffer), 4_8)
__caf_subscript = ((int(2, kind=8) - int(1, kind=8) + int(1, kind=8))/int(1, kind=8) > 0_8 ? (int(2, kind=8) - int(1,&
         kind=8) + int(1, kind=8))/int(1, kind=8) : 0_8)
call __module_4_prif_prif_initial_team_index(__cac_a__coarray_handle, [int(1, kind=8)], __caf_image1)
deallocate(__caf_buffer1) ! Implicit deallocate
allocate(__caf_buffer1(int(__caf_subscript, kind=4)))
call set_shape(__caf_buffer1)
if (__caf_subscript > 0_8) then
    call __module_4_prif_prif_put_strided(__caf_image1, __cac_a__coarray_handle, 0_8 + (int(1, kind=8) - lbound(a, 1,&
         kind=8))*1_8*4_8, [int(1, kind=8)*1_8*4_8], c_loc(__caf_buffer1), [4_8], 4_8, [__caf_subscript])
end if
call __module_4_prif_prif_initial_team_index(__cac_r__coarray_handle, [int(1, kind=8)], __caf_image2)
call random_number(__caf_buffer2)
call __module_4_prif_prif_put(__caf_image2, __cac_r__coarray_handle, 0_8, c_loc(__caf_buffer2), 4_8)
call __module_4_prif_prif_initial_team_index(__cac_x__coarray_handle, [int(1, kind=8)], __caf_image3)
__caf_result = take(__caf_buffer3)
call __module_4_prif_prif_put(__caf_image3, __cac_x__coarray_handle, 0_8, c_loc(__caf_buffer3), 4_8)
i = __caf_result
call __module_4_prif_prif_initial_team_index(__cac_s__coarray_handle, [int(1, kind=8)], __caf_image4)
call set_len(__caf_buffer4)
call __module_4_prif_prif_put(__caf_image4, __cac_s__coarray_handle, 0_8, c_loc(__caf_buffer4), 4_8)
call __module_4_prif_prif_initial_team_index(__cac_s__coarray_handle, [int(1, kind=8)], __caf_image5)
call set_four(__caf_buffer5)
call __module_4_prif_prif_put(__caf_image5, __cac_s__coarray_handle, 0_8, c_loc(__caf_buffer5), 4_8)
call __module_4_prif_prif_initial_team_index(__cac_t__coarray_handle, [int(1, kind=8)], __caf_image6)
__caf_buffer6%k = 7
call set_init(__caf_buffer6)
call __module_4_prif_prif_put(__caf_image6, __cac_t__coarray_handle, 0_8, c_loc(__caf_buffer6), 8_8)
call __module_4_prif_prif_initial_team_index(__cac_x__coarray_handle, [int(1, kind=8)], __caf_image7)
call __module_4_prif_prif_get(__caf_image7, __cac_x__coarray_handle, 0_8, c_loc(__caf_buffer7), 4_8)
call add(__caf_buffer7)
call __module_4_prif_prif_put(__caf_image7, __cac_x__coarray_handle, 0_8, c_loc(__caf_buffer7), 4_8)
__caf_subscript1 = int(lbound(a, 1), kind=8)
__caf_subscript2 = int(ubound(a, 1), kind=8)
__caf_subscript3 = ((__caf_subscript2 - __caf_subscript1 + int(1, kind=8))/int(1,&
         kind=8) > 0_8 ? (__caf_subscript2 - __caf_subscript1 + int(1, kind=8))/int(1, kind=8) : 0_8)
call __module_4_prif_prif_initial_team_index(__cac_a__coarray_handle, [int(1, kind=8)], __caf_image8)
deallocate(__caf_buffer8) ! Implicit deallocate
allocate(__caf_buffer8(int(__caf_subscript3, kind=4)))
if (__caf_subscript3 > 0_8) then
    call __module_4_prif_prif_get_strided(__caf_image8, __cac_a__coarray_handle, 0_8 + (__caf_subscript1 - lbound(a, 1,&
         kind=8))*1_8*4_8, [int(1, kind=8)*1_8*4_8], c_loc(__caf_buffer8), [4_8], 4_8, [__caf_subscript3])
end if
call set_two(__caf_buffer8)
if (__caf_subscript3 > 0_8) then
    call __module_4_prif_prif_put_strided(__caf_image8, __cac_a__coarray_handle, 0_8 + (__caf_subscript1 - lbound(a, 1,&
         kind=8))*1_8*4_8, [int(1, kind=8)*1_8*4_8], c_loc(__caf_buffer8), [4_8], 4_8, [__caf_subscript3])
end if
call __module_4_prif_prif_initial_team_index(__cac_u__coarray_handle, [int(1, kind=8)], __caf_image9)
call __module_4_prif_prif_get(__caf_image9, __cac_u__coarray_handle, 0_8, c_loc(__caf_buffer9), 4_8)
call set_fin(__caf_buffer9)
call __module_4_prif_prif_put(__caf_image9, __cac_u__coarray_handle, 0_8, c_loc(__caf_buffer9), 4_8)
call __module_4_prif_prif_stop(.false.)

contains

subroutine __lfortran_global_init_coarray_intent_out_01()
    logical(4), save :: __lfortran_global_init_done = .false.
    if (.not. __lfortran_global_init_done) then
        __lfortran_global_init_done = .true.
        call __module_4_prif_prif_init()
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8*int(4, kind=8), null(),&
         __cac_a__coarray_handle, __cac_a__coarray_data)
        call c_f_pointer(__cac_a__coarray_data, a, [4], [1])
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(), __cac_r__coarray_handle,&
         __cac_r__coarray_data)
        call c_f_pointer(__cac_r__coarray_data, r)
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(), __cac_s__coarray_handle,&
         __cac_s__coarray_data)
        call c_f_pointer(__cac_s__coarray_data, s)
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 8_8, null(), __cac_t__coarray_handle,&
         __cac_t__coarray_data)
        call c_f_pointer(__cac_t__coarray_data, t)
        t%k = 7
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(), __cac_u__coarray_handle,&
         __cac_u__coarray_data)
        call c_f_pointer(__cac_u__coarray_data, u)
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(), __cac_x__coarray_handle,&
         __cac_x__coarray_data)
        call c_f_pointer(__cac_x__coarray_data, x)
        call __module_4_prif_prif_sync_all()
    end if
end subroutine __lfortran_global_init_coarray_intent_out_01

subroutine add(v)
    integer(4), intent(inout) :: v
    v = v + 1
end subroutine add

subroutine set(v)
    integer(4), intent(out) :: v
    v = 1
end subroutine set

subroutine set_four(c)
    character(len=4, kind=1), intent(out) :: c
    c = "wxyz"
end subroutine set_four

subroutine set_init(v)
    type(init), intent(out) :: v
    v%l = 6
end subroutine set_init

subroutine set_len(c)
    character(len=*, kind=1), intent(out) :: c
    c = "wxyz"
end subroutine set_len

subroutine set_shape(v)
    integer(4), dimension(:), intent(out) :: v
    v = 2
end subroutine set_shape

subroutine set_two(v)
    integer(4), dimension(2), intent(out) :: v
    v = 5
end subroutine set_two

integer(4) function take(v)
    integer(4), intent(out) :: v
    v = 3
    take = 4
end function take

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
    subroutine __module_4_prif_prif_get_strided(image_num, coarray_handle, offset, remote_stride, current_image_buffer,&
         current_image_stride, element_size, extent, stat, errmsg, errmsg_alloc)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        type(c_ptr), intent(in) :: current_image_buffer
        integer(8), dimension(:), intent(in) :: current_image_stride
        integer(8), intent(in) :: element_size
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(8), dimension(:), intent(in) :: extent
        integer(4), intent(in) :: image_num
        integer(8), intent(in) :: offset
        integer(8), dimension(:), intent(in) :: remote_stride
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_get_strided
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
    subroutine __module_4_prif_prif_put(image_num, coarray_handle, offset, current_image_buffer, size_in_bytes, stat,&
         errmsg, errmsg_alloc)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        type(c_ptr), intent(in) :: current_image_buffer
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(in) :: image_num
        integer(8), intent(in) :: offset
        integer(8), intent(in) :: size_in_bytes
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_put
end interface

interface
    subroutine __module_4_prif_prif_put_strided(image_num, coarray_handle, offset, remote_stride, current_image_buffer,&
         current_image_stride, element_size, extent, stat, errmsg, errmsg_alloc)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        type(c_ptr), intent(in) :: current_image_buffer
        integer(8), dimension(:), intent(in) :: current_image_stride
        integer(8), intent(in) :: element_size
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(8), dimension(:), intent(in) :: extent
        integer(4), intent(in) :: image_num
        integer(8), intent(in) :: offset
        integer(8), dimension(:), intent(in) :: remote_stride
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_put_strided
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

end program coarray_intent_out_01
