module coarray_component_01_m
implicit none
type :: grid_t
    integer(4) :: n = 0
    real(4), dimension(:, :), pointer :: v => null()
    type(prif_coarray_handle) :: v__coarray_handle
end type grid_t

contains

subroutine shift(g, img)
    real(4), dimension(:), allocatable :: __caf_buffer
    integer(4) :: __caf_image
    integer(8) :: __caf_subscript
    integer(8) :: __caf_subscript1
    integer(8) :: __caf_subscript2
    type(grid_t), intent(inout) :: g
    integer(4), intent(in) :: img
    __caf_subscript = int(lbound(g%v, 1), kind=8)
    __caf_subscript1 = int(ubound(g%v, 1), kind=8)
    __caf_subscript2 = ((__caf_subscript1 - __caf_subscript + int(1, kind=8))/int(1,&
         kind=8) > 0_8 ? (__caf_subscript1 - __caf_subscript + int(1, kind=8))/int(1, kind=8) : 0_8)
    call __module_4_prif_prif_initial_team_index(g%v__coarray_handle, [int(img, kind=8)], __caf_image)
    deallocate(__caf_buffer) ! Implicit deallocate
    allocate(__caf_buffer(int(__caf_subscript2, kind=4)))
    __caf_buffer = g%v(lbound(g%v, 1):ubound(g%v, 1), 2)
    if (__caf_subscript2 > 0_8) then
        call __module_4_prif_prif_put_strided(__caf_image, g%v__coarray_handle, 0_8 + (__caf_subscript - int(lbound(g%v,&
         1), kind=8))*1_8*4_8 + (int(1, kind=8) - int(lbound(g%v, 2), kind=8))*1_8*int(size(g%v, 1), kind=8)*4_8, [int(1,&
         kind=8)*1_8*4_8], c_loc(__caf_buffer), [4_8], 4_8, [__caf_subscript2])
    end if
end subroutine shift

end module coarray_component_01_m

type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_component_01
use coarray_component_01_m, only: grid_t
use coarray_component_01_m, only: shift
implicit none
real(4), dimension(:), allocatable :: __caf_buffer
real(4) :: __caf_buffer1
type(c_ptr) :: __caf_data
integer(4) :: __caf_image
integer(4) :: __caf_image1
integer(8) :: __caf_subscript
integer(8) :: __caf_subscript1
integer(8) :: __caf_subscript2
type(grid_t) :: g
integer(4) :: me
integer(4) :: n
real(4), dimension(3) :: r
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
me = lcompilers_prif_this_image()
n = lcompilers_prif_num_images()
g%n = 3
if (associated(g%v)) then
    call __module_4_prif_prif_error_stop(.false.,&
         stop_code_char="Attempt to allocate an already allocated allocatable variable")
else
    call __module_4_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8*int(g%n, kind=8)*int(2, kind=8),&
         null(), g%v__coarray_handle, __caf_data)
    call c_f_pointer(__caf_data, g%v, [g%n, 2], [1, 1])
end if
g%v(lbound(g%v, 1):ubound(g%v, 1), 1) = real(0, kind=4)
g%v(lbound(g%v, 1):ubound(g%v, 1), 2) = real(me, kind=4)
call __module_4_prif_prif_sync_all()
if (me == 1) then
    call shift(g, n)
end if
call __module_4_prif_prif_sync_all()
__caf_subscript = int(lbound(g%v, 1), kind=8)
__caf_subscript1 = int(ubound(g%v, 1), kind=8)
__caf_subscript2 = ((__caf_subscript1 - __caf_subscript + int(1, kind=8))/int(1,&
         kind=8) > 0_8 ? (__caf_subscript1 - __caf_subscript + int(1, kind=8))/int(1, kind=8) : 0_8)
call __module_4_prif_prif_initial_team_index(g%v__coarray_handle, [int(n, kind=8)], __caf_image)
deallocate(__caf_buffer) ! Implicit deallocate
allocate(__caf_buffer(int(__caf_subscript2, kind=4)))
if (__caf_subscript2 > 0_8) then
    call __module_4_prif_prif_get_strided(__caf_image, g%v__coarray_handle, 0_8 + (__caf_subscript - int(lbound(g%v, 1),&
         kind=8))*1_8*4_8 + (int(1, kind=8) - int(lbound(g%v, 2), kind=8))*1_8*int(size(g%v, 1), kind=8)*4_8, [int(1,&
         kind=8)*1_8*4_8], c_loc(__caf_buffer), [4_8], 4_8, [__caf_subscript2])
end if
r = __caf_buffer
if (Any(r /= real(1, kind=4))) then
    call __module_4_prif_prif_error_stop(.false., 1)
end if
call __module_4_prif_prif_initial_team_index(g%v__coarray_handle, [int(n, kind=8)], __caf_image1)
call __module_4_prif_prif_get(__caf_image1, g%v__coarray_handle, 0_8 + (int(2, kind=8) - int(lbound(g%v, 1),&
         kind=8))*1_8*4_8 + (int(2, kind=8) - int(lbound(g%v, 2), kind=8))*1_8*int(size(g%v, 1), kind=8)*4_8,&
         c_loc(__caf_buffer1), 4_8)
if (__caf_buffer1 /= real(n, kind=4)) then
    call __module_4_prif_prif_error_stop(.false., 2)
end if
call __module_4_prif_prif_sync_all()
if (associated(g%v)) then
    call __module_4_prif_prif_deallocate_coarray(g%v__coarray_handle)
    nullify (g%v)
else
    call __module_4_prif_prif_error_stop(.false.,&
         stop_code_char="Attempt to deallocate an unallocated allocatable variable")
end if
if (associated(g%v)) then
    call __module_4_prif_prif_error_stop(.false., 3)
end if
if (me == 1) then
    print *, "ok"
end if
call __module_4_prif_prif_stop(.false.)

contains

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
    subroutine __module_4_prif_prif_deallocate_coarray(coarray_handle, stat, errmsg, errmsg_alloc)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(out), optional :: stat
    end subroutine __module_4_prif_prif_deallocate_coarray
end interface

interface
    subroutine __module_4_prif_prif_error_stop(quiet, stop_code_int, stop_code_char)
        logical(1), intent(in) :: quiet
        character(len=*, kind=1), intent(in), optional :: stop_code_char
        integer(4), intent(in), optional :: stop_code_int
    end subroutine __module_4_prif_prif_error_stop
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
    subroutine __module_4_prif_prif_num_images(num_images)
        integer(4), intent(out) :: num_images
    end subroutine __module_4_prif_prif_num_images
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

integer(4) function lcompilers_prif_num_images()
    call __module_4_prif_prif_num_images(lcompilers_prif_num_images)
end function lcompilers_prif_num_images

integer(4) function lcompilers_prif_this_image()
    call __module_4_prif_prif_this_image_no_coarray(this_image=lcompilers_prif_this_image)
end function lcompilers_prif_this_image

interface
    subroutine prif_coarray_cleanup_interface(handle) bind(c)
        type(prif_coarray_handle), intent(in), value :: handle
    end subroutine prif_coarray_cleanup_interface
end interface

end program coarray_component_01
