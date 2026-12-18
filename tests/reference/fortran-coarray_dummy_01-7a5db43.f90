module coarray_dummy_01_m
implicit none

contains

subroutine get_put(x, s, img, x__coarray_handle, s__coarray_handle)
    type(c_ptr) :: __caf_base
    type(c_ptr) :: __caf_base1
    integer(4) :: __caf_buffer
    integer(4) :: __caf_buffer1
    integer(4), dimension(:), allocatable :: __caf_buffer2
    integer(4) :: __caf_image
    integer(4) :: __caf_image1
    integer(4) :: __caf_image2
    integer(8) :: __caf_subscript
    integer(4), intent(in) :: img
    integer(4), intent(inout) :: s
    type(prif_coarray_handle) :: s__coarray_alias
    type(prif_coarray_handle), intent(in) :: s__coarray_handle
    integer(4), dimension(2) :: v
    integer(4), dimension(:), intent(inout) :: x
    type(prif_coarray_handle) :: x__coarray_alias
    type(prif_coarray_handle), intent(in) :: x__coarray_handle
    integer(8) :: x__coarray_stride
    call prif_local_data_pointer(s__coarray_handle, __caf_base)
    call __module_prif_prif_alias_create(s__coarray_handle, [1_8], [integer(8) :: ], int(transfer(c_loc(s), 0_8),&
         kind=8) - int(transfer(__caf_base, 0_8), kind=8), s__coarray_alias)
    call prif_local_data_pointer(x__coarray_handle, __caf_base1)
    call __module_prif_prif_alias_create(x__coarray_handle, [1_8], [integer(8) :: ], int(transfer(c_loc(x), 0_8),&
         kind=8) - int(transfer(__caf_base1, 0_8), kind=8), x__coarray_alias)
    if (int(size(x, 1), kind=8) > 1_8) then
        x__coarray_stride = int(transfer(c_loc(x(lbound(x, 1_8) + 1_8)), 0_8), kind=8) - int(transfer(c_loc(x(lbound(x,&
         1_8))), 0_8), kind=8)
    else
        x__coarray_stride = 0_8
    end if
    __caf_subscript = ((int(3, kind=8) - int(1, kind=8) + int(2, kind=8))/int(2, kind=8) > 0_8 ? (int(3, kind=8) - int(1,&
         kind=8) + int(2, kind=8))/int(2, kind=8) : 0_8)
    call __module_prif_prif_initial_team_index(x__coarray_alias, [int(img, kind=8)], __caf_image2)
    deallocate(__caf_buffer2) ! Implicit deallocate
    allocate(__caf_buffer2(int(__caf_subscript, kind=4)))
    if (__caf_subscript > 0_8) then
        call __module_prif_prif_get_strided(__caf_image2, x__coarray_alias, 0_8 + (int(1, kind=8) - int(lbound(x, 1),&
         kind=8))*x__coarray_stride, [int(2, kind=8)*x__coarray_stride], c_loc(__caf_buffer2), [4_8], 4_8, [__caf_subscript])
    end if
    v = __caf_buffer2
    call __module_prif_prif_initial_team_index(x__coarray_alias, [int(img, kind=8)], __caf_image)
    __caf_buffer = v(1) + v(2)
    call __module_prif_prif_put(__caf_image, x__coarray_alias, 0_8 + (int(2, kind=8) - int(lbound(x, 1),&
         kind=8))*x__coarray_stride, c_loc(__caf_buffer), 4_8)
    call __module_prif_prif_initial_team_index(s__coarray_alias, [int(img, kind=8)], __caf_image1)
    __caf_buffer1 = Sum(v)
    call __module_prif_prif_put(__caf_image1, s__coarray_alias, 0_8, c_loc(__caf_buffer1), 4_8)
    call __module_prif_prif_alias_destroy(s__coarray_alias)
    call __module_prif_prif_alias_destroy(x__coarray_alias)
end subroutine get_put

subroutine put_alloc(y, img, y__coarray_handle)
    integer(4), intent(in) :: img
    integer(4), dimension(:), pointer, intent(inout) :: y
    type(c_ptr) :: y__coarray_data
    type(prif_coarray_handle), intent(inout) :: y__coarray_handle
    call lcompilers_prif_put_integer(4)(y__coarray_handle, [int(img, kind=8)], (int(0, kind=8) + int(2 - lbound(y, 1),&
         kind=8)*int(1, kind=8))*4_8, -y(1))
end subroutine put_alloc

end module coarray_dummy_01_m

type :: __module_prif_prif_dummy_team_descriptor
end type __module_prif_prif_dummy_team_descriptor

type :: __module_prif_prif_team_type
    type(__module_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_dummy_01
use coarray_dummy_01_m, only: get_put
use coarray_dummy_01_m, only: put_alloc
implicit none
integer(4), dimension(:), pointer :: a
integer(4), dimension(:), pointer :: b
integer(4) :: i
integer(4) :: lfortran_implied_do_i
integer(4) :: lfortran_implied_do_i1
integer(4) :: n
integer(4), pointer :: s
integer(4) :: stat
call __module_prif_prif_init(stat)
call __module_prif_prif_sync_all()
n = lcompilers_prif_num_images()
a = [(lfortran_implied_do_i, lfortran_implied_do_i = 1, 10)]
s = 0
if (associated(b)) then
    call __module_prif_prif_error_stop(.false.,&
         stop_code_char="Attempt to allocate an already allocated allocatable variable")
else
    call __module_prif_prif_allocate_coarray([int(1, kind=8)], [integer(8) :: ], 4_8*int(2, kind=8), null(),&
         __cac_b__coarray_handle, __cac_b__coarray_data)
    call c_f_pointer(__cac_b__coarray_data, b, [2], [1])
end if
b = lcompilers_prif_this_image()
call __module_prif_prif_sync_all()
if (lcompilers_prif_this_image() == 1) then
    call get_put(a(1:10:2), s, n, __cac_a__coarray_handle, __cac_s__coarray_handle)
    call put_alloc(b, n, __cac_b__coarray_handle)
end if
call __module_prif_prif_sync_all()
if (lcompilers_prif_this_image() == n) then
    if (a(3) /= 6 .or. Count(a /= [(lfortran_implied_do_i1, lfortran_implied_do_i1 = 1, 10)]) /= 1) then
        call __module_prif_prif_error_stop(.false., 1)
    end if
    if (s /= 6) then
        call __module_prif_prif_error_stop(.false., 2)
    end if
    if (b(2) /= (-1)) then
        call __module_prif_prif_error_stop(.false., 3)
    end if
end if
call __module_prif_prif_sync_all()
if (lcompilers_prif_this_image() == 1) then
    print *, "ok"
end if
call __module_prif_prif_stop(.false.)

contains

subroutine __lfortran_global_init_coarray_dummy_01()
    logical(4), save :: __lfortran_global_init_done = .false.
    integer(4) :: stat
    if (.not. __lfortran_global_init_done) then
        __lfortran_global_init_done = .true.
        call __module_prif_prif_init(stat)
        call __module_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8*int(10, kind=8), null(),&
         __cac_a__coarray_handle, __cac_a__coarray_data)
        call c_f_pointer(__cac_a__coarray_data, a, [10], [1])
        call __module_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(), __cac_s__coarray_handle,&
         __cac_s__coarray_data)
        call c_f_pointer(__cac_s__coarray_data, s)
    end if
end subroutine __lfortran_global_init_coarray_dummy_01

interface
    subroutine __module_prif_prif_alias_create(source_handle, alias_lcobounds, alias_ucobounds, data_pointer_offset,&
         alias_handle)
        type(prif_coarray_handle), intent(out) :: alias_handle
        integer(8), dimension(:), intent(in) :: alias_lcobounds
        integer(8), dimension(:), intent(in) :: alias_ucobounds
        integer(8), intent(in) :: data_pointer_offset
        type(prif_coarray_handle), intent(in) :: source_handle
    end subroutine __module_prif_prif_alias_create
end interface

interface
    subroutine __module_prif_prif_alias_destroy(alias_handle)
        type(prif_coarray_handle), intent(in) :: alias_handle
    end subroutine __module_prif_prif_alias_destroy
end interface

interface
    subroutine __module_prif_prif_allocate_coarray(lcobounds, ucobounds, size_in_bytes, final_proc, coarray_handle,&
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
    end subroutine __module_prif_prif_allocate_coarray
end interface

interface
    subroutine __module_prif_prif_error_stop(quiet, stop_code_int, stop_code_char)
        logical(1), intent(in) :: quiet
        character(len=*, kind=1), intent(in), optional :: stop_code_char
        integer(4), intent(in), optional :: stop_code_int
    end subroutine __module_prif_prif_error_stop
end interface

interface
    subroutine __module_prif_prif_get_strided(image_num, coarray_handle, offset, remote_stride, current_image_buffer,&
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
    end subroutine __module_prif_prif_get_strided
end interface

interface
    subroutine __module_prif_prif_init(stat)
        integer(4), intent(out) :: stat
    end subroutine __module_prif_prif_init
end interface

interface
    subroutine __module_prif_prif_initial_team_index(coarray_handle, sub, initial_team_index, stat)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        integer(4), intent(out) :: initial_team_index
        integer(4), intent(out), optional :: stat
        integer(8), dimension(:), intent(in) :: sub
    end subroutine __module_prif_prif_initial_team_index
end interface

interface
    subroutine __module_prif_prif_num_images(num_images)
        integer(4), intent(out) :: num_images
    end subroutine __module_prif_prif_num_images
end interface

interface
    subroutine __module_prif_prif_put(image_num, coarray_handle, offset, current_image_buffer, size_in_bytes, stat,&
         errmsg, errmsg_alloc)
        type(prif_coarray_handle), intent(in) :: coarray_handle
        type(c_ptr), intent(in) :: current_image_buffer
        character(len=*, kind=1), intent(inout), optional :: errmsg
        character(len=:, kind=1), allocatable, intent(inout), optional :: errmsg_alloc
        integer(4), intent(in) :: image_num
        integer(8), intent(in) :: offset
        integer(8), intent(in) :: size_in_bytes
        integer(4), intent(out), optional :: stat
    end subroutine __module_prif_prif_put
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

integer(4) function lcompilers_prif_num_images()
    call __module_prif_prif_num_images(lcompilers_prif_num_images)
end function lcompilers_prif_num_images

subroutine lcompilers_prif_put_integer(4)(coarray_handle, sub, offset, value)
    type(prif_coarray_handle), intent(in) :: coarray_handle
    integer(4) :: image_num
    integer(8), intent(in), value :: offset
    integer(8), dimension(:), intent(in), value :: sub
    integer(4), intent(in), value :: value
    call __module_prif_prif_initial_team_index(coarray_handle, sub, image_num)
    call __module_prif_prif_put(image_num, coarray_handle, offset, c_loc(value), 4_8)
end subroutine lcompilers_prif_put_integer(4)

integer(4) function lcompilers_prif_this_image()
    call __module_prif_prif_this_image_no_coarray(this_image=lcompilers_prif_this_image)
end function lcompilers_prif_this_image

interface
    subroutine prif_coarray_cleanup_interface(handle) bind(c)
        type(prif_coarray_handle), intent(in), value :: handle
    end subroutine prif_coarray_cleanup_interface
end interface

interface
    subroutine prif_local_data_pointer(coarray_handle, local_data) bind(c, name = "prif_local_data_pointer")
        type(prif_coarray_handle), intent(in), value :: coarray_handle
        type(c_ptr), intent(out) :: local_data
    end subroutine prif_local_data_pointer
end interface

end program coarray_dummy_01
