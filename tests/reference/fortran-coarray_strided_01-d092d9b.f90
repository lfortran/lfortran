module coarray_strided_01_m
implicit none

contains

subroutine get_put(x, img, v, x__coarray_handle)
    type(c_ptr) :: __caf_base
    real(4), dimension(:), allocatable :: __caf_buffer
    real(4), dimension(:, :), allocatable :: __caf_buffer1
    integer(4) :: __caf_image
    integer(4) :: __caf_image1
    integer(8) :: __caf_subscript
    integer(8) :: __caf_subscript1
    integer(8) :: __caf_subscript2
    integer(8) :: __caf_subscript3
    integer(8) :: __caf_subscript4
    integer(8) :: __caf_subscript5
    integer(8) :: __caf_subscript6
    integer(4), intent(in) :: img
    real(4), dimension(:, :), intent(out) :: v
    real(4), dimension(:, :), intent(inout) :: x
    type(prif_coarray_handle) :: x__coarray_alias
    type(prif_coarray_handle), intent(in) :: x__coarray_handle
    integer(8) :: x__coarray_stride
    integer(8) :: x__coarray_stride1
    call prif_local_data_pointer(x__coarray_handle, __caf_base)
    call __module_4_prif_prif_alias_create(x__coarray_handle, [1_8], [integer(8) :: ], int(transfer(c_loc(x), 0_8),&
         kind=8) - int(transfer(__caf_base, 0_8), kind=8), x__coarray_alias)
    if (int(size(x, 1), kind=8) > 1_8) then
        x__coarray_stride = int(transfer(c_loc(x(lbound(x, 1_8) + 1_8, lbound(x, 2_8))), 0_8),&
         kind=8) - int(transfer(c_loc(x(lbound(x, 1_8), lbound(x, 2_8))), 0_8), kind=8)
    else
        x__coarray_stride = 0_8
    end if
    if (int(size(x, 2), kind=8) > 1_8) then
        x__coarray_stride1 = int(transfer(c_loc(x(lbound(x, 1_8), lbound(x, 2_8) + 1_8)), 0_8),&
         kind=8) - int(transfer(c_loc(x(lbound(x, 1_8), lbound(x, 2_8))), 0_8), kind=8)
    else
        x__coarray_stride1 = 0_8
    end if
    __caf_subscript3 = ((int(3, kind=8) - int(1, kind=8) + int(2, kind=8))/int(2, kind=8) > 0_8 ? (int(3,&
         kind=8) - int(1, kind=8) + int(2, kind=8))/int(2, kind=8) : 0_8)
    __caf_subscript4 = int(lbound(x, 2), kind=8)
    __caf_subscript5 = int(ubound(x, 2), kind=8)
    __caf_subscript6 = ((__caf_subscript5 - __caf_subscript4 + int(1, kind=8))/int(1,&
         kind=8) > 0_8 ? (__caf_subscript5 - __caf_subscript4 + int(1, kind=8))/int(1, kind=8) : 0_8)
    call __module_4_prif_prif_initial_team_index(x__coarray_alias, [int(img, kind=8)], __caf_image1)
    deallocate(__caf_buffer1) ! Implicit deallocate
    allocate(__caf_buffer1(int(__caf_subscript3, kind=4), int(__caf_subscript6, kind=4)))
    if (__caf_subscript3 > 0_8 .and. __caf_subscript6 > 0_8) then
        call __module_4_prif_prif_get_strided(__caf_image1, x__coarray_alias, 0_8 + (int(1, kind=8) - int(lbound(x, 1),&
         kind=8))*x__coarray_stride + (__caf_subscript4 - int(lbound(x, 2), kind=8))*x__coarray_stride1, [int(2,&
         kind=8)*x__coarray_stride, int(1, kind=8)*x__coarray_stride1], c_loc(__caf_buffer1), [4_8, 4_8*__caf_subscript3], 4_8,&
         [__caf_subscript3, __caf_subscript6])
    end if
    v = __caf_buffer1
    __caf_subscript = int(lbound(x, 2), kind=8)
    __caf_subscript1 = int(ubound(x, 2), kind=8)
    __caf_subscript2 = ((__caf_subscript1 - __caf_subscript + int(1, kind=8))/int(1,&
         kind=8) > 0_8 ? (__caf_subscript1 - __caf_subscript + int(1, kind=8))/int(1, kind=8) : 0_8)
    call __module_4_prif_prif_initial_team_index(x__coarray_alias, [int(img, kind=8)], __caf_image)
    deallocate(__caf_buffer) ! Implicit deallocate
    allocate(__caf_buffer(int(__caf_subscript2, kind=4)))
    __caf_buffer = real(-1, kind=4)
    if (__caf_subscript2 > 0_8) then
        call __module_4_prif_prif_put_strided(__caf_image, x__coarray_alias, 0_8 + (int(2, kind=8) - int(lbound(x, 1),&
         kind=8))*x__coarray_stride + (__caf_subscript - int(lbound(x, 2), kind=8))*x__coarray_stride1, [int(1,&
         kind=8)*x__coarray_stride1], c_loc(__caf_buffer), [4_8], 4_8, [__caf_subscript2])
    end if
    call __module_4_prif_prif_alias_destroy(x__coarray_alias)
end subroutine get_put

end module coarray_strided_01_m

type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_strided_01
use coarray_strided_01_m, only: get_put
implicit none
real(4), dimension(:, :), allocatable :: __caf_buffer
real(4), dimension(:, :), allocatable :: __caf_buffer1
real(4), dimension(:, :), allocatable :: __caf_buffer2
integer(4) :: __caf_image
integer(4) :: __caf_image1
integer(4) :: __caf_image2
integer(8) :: __caf_subscript
integer(8) :: __caf_subscript1
integer(8) :: __caf_subscript2
integer(8) :: __caf_subscript3
integer(8) :: __caf_subscript4
integer(8) :: __caf_subscript5
real(4), dimension(:, :), pointer :: __libasr_created__array_section_
real(4), dimension(:, :), pointer :: __libasr_created__array_section_pointer_
logical(4) :: __libasr_created__intrinsic_array_function_Any
logical(4) :: __libasr_created__intrinsic_array_function_Any1
logical(4) :: __libasr_created__intrinsic_array_function_Any2
logical(4) :: __libasr_created__intrinsic_array_function_Any3
logical(4) :: __libasr_created__intrinsic_array_function_Any4
real(4), dimension(:, :), pointer :: __libasr_created__subroutine_call_get_put
real(4), dimension(:, :), pointer :: __libasr_created__subroutine_call_get_put1
real(4), dimension(:, :, :), pointer :: a
real(4), dimension(2, 3) :: b
real(4), dimension(6, 6) :: c
real(4), dimension(3, 7) :: e
integer(4) :: i
integer(4) :: j
integer(4) :: k
real(4), dimension(4, 5, 3) :: m
integer(4) :: me
integer(4) :: n
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
me = lcompilers_prif_this_image()
n = lcompilers_prif_num_images()
do k = 1, 3
    do j = 1, 5
        do i = 1, 4
            a(i, j, k) = real(1000*me + 100*i + 10*j + k, kind=4)
            m(i, j, k) = real(1000*n + 100*i + 10*j + k, kind=4)
        end do
    end do
end do
call __module_4_prif_prif_sync_all()
__caf_subscript = ((int(4, kind=8) - int(1, kind=8) + int(3, kind=8))/int(3, kind=8) > 0_8 ? (int(4, kind=8) - int(1,&
         kind=8) + int(3, kind=8))/int(3, kind=8) : 0_8)
__caf_subscript1 = ((int(4, kind=8) - int(2, kind=8) + int(1, kind=8))/int(1, kind=8) > 0_8 ? (int(4, kind=8) - int(2,&
         kind=8) + int(1, kind=8))/int(1, kind=8) : 0_8)
call __module_4_prif_prif_initial_team_index(__cac_a__coarray_handle, [int(n, kind=8)], __caf_image)
deallocate(__caf_buffer) ! Implicit deallocate
allocate(__caf_buffer(int(__caf_subscript, kind=4), int(__caf_subscript1, kind=4)))
if (__caf_subscript > 0_8 .and. __caf_subscript1 > 0_8) then
    call __module_4_prif_prif_get_strided(__caf_image, __cac_a__coarray_handle, 0_8 + (int(1, kind=8) - int(lbound(a, 1),&
         kind=8))*1_8*4_8 + (int(2, kind=8) - int(lbound(a, 2), kind=8))*1_8*int(size(a, 1), kind=8)*4_8 + (int(3,&
         kind=8) - int(lbound(a, 3), kind=8))*1_8*int(size(a, 1), kind=8)*int(size(a, 2), kind=8)*4_8, [int(3, kind=8)*1_8*4_8,&
         int(1, kind=8)*1_8*int(size(a, 1), kind=8)*4_8], c_loc(__caf_buffer), [4_8, 4_8*__caf_subscript], 4_8,&
         [__caf_subscript, __caf_subscript1])
end if
b = __caf_buffer
__libasr_created__intrinsic_array_function_Any = Any(b /= m(1:4:3, 2:4, 3))
if (__libasr_created__intrinsic_array_function_Any) then
    call __module_4_prif_prif_error_stop(.false., 1)
end if
c = real(0, kind=4)
__libasr_created__array_section_ => c(1:6:3, 2:6:2)
__caf_subscript2 = ((int(3, kind=8) - int(2, kind=8) + int(1, kind=8))/int(1, kind=8) > 0_8 ? (int(3, kind=8) - int(2,&
         kind=8) + int(1, kind=8))/int(1, kind=8) : 0_8)
__caf_subscript3 = ((int(5, kind=8) - int(1, kind=8) + int(2, kind=8))/int(2, kind=8) > 0_8 ? (int(5, kind=8) - int(1,&
         kind=8) + int(2, kind=8))/int(2, kind=8) : 0_8)
call __module_4_prif_prif_initial_team_index(__cac_a__coarray_handle, [int(n, kind=8)], __caf_image1)
deallocate(__caf_buffer1) ! Implicit deallocate
allocate(__caf_buffer1(int(__caf_subscript2, kind=4), int(__caf_subscript3, kind=4)))
if (__caf_subscript2 > 0_8 .and. __caf_subscript3 > 0_8) then
    call __module_4_prif_prif_get_strided(__caf_image1, __cac_a__coarray_handle, 0_8 + (int(2, kind=8) - int(lbound(a,&
         1), kind=8))*1_8*4_8 + (int(1, kind=8) - int(lbound(a, 2), kind=8))*1_8*int(size(a, 1), kind=8)*4_8 + (int(2,&
         kind=8) - int(lbound(a, 3), kind=8))*1_8*int(size(a, 1), kind=8)*int(size(a, 2), kind=8)*4_8, [int(1, kind=8)*1_8*4_8,&
         int(2, kind=8)*1_8*int(size(a, 1), kind=8)*4_8], c_loc(__caf_buffer1), [4_8, 4_8*__caf_subscript2], 4_8,&
         [__caf_subscript2, __caf_subscript3])
end if
__libasr_created__array_section_ = __caf_buffer1
__libasr_created__intrinsic_array_function_Any1 = Any(c(1:6:3, 2:6:2) /= m(2:3, 1:5:2, 2))
if (__libasr_created__intrinsic_array_function_Any1) then
    call __module_4_prif_prif_error_stop(.false., 2)
end if
call __module_4_prif_prif_sync_all()
if (me == 1) then
    __libasr_created__array_section_pointer_ => c(1:4, 2:6:4)
    __caf_subscript4 = ((int(5, kind=8) - int(2, kind=8) + int(1, kind=8))/int(1, kind=8) > 0_8 ? (int(5,&
         kind=8) - int(2, kind=8) + int(1, kind=8))/int(1, kind=8) : 0_8)
    __caf_subscript5 = ((int(3, kind=8) - int(1, kind=8) + int(2, kind=8))/int(2, kind=8) > 0_8 ? (int(3,&
         kind=8) - int(1, kind=8) + int(2, kind=8))/int(2, kind=8) : 0_8)
    call __module_4_prif_prif_initial_team_index(__cac_a__coarray_handle, [int(n, kind=8)], __caf_image2)
    deallocate(__caf_buffer2) ! Implicit deallocate
    allocate(__caf_buffer2(int(__caf_subscript4, kind=4), int(__caf_subscript5, kind=4)))
    __caf_buffer2 = __libasr_created__array_section_pointer_
    if (__caf_subscript4 > 0_8 .and. __caf_subscript5 > 0_8) then
        call __module_4_prif_prif_put_strided(__caf_image2, __cac_a__coarray_handle, 0_8 + (int(2,&
         kind=8) - int(lbound(a, 1), kind=8))*1_8*4_8 + (int(2, kind=8) - int(lbound(a, 2), kind=8))*1_8*int(size(a, 1),&
         kind=8)*4_8 + (int(1, kind=8) - int(lbound(a, 3), kind=8))*1_8*int(size(a, 1), kind=8)*int(size(a, 2), kind=8)*4_8,&
         [int(1, kind=8)*1_8*int(size(a, 1), kind=8)*4_8, int(2, kind=8)*1_8*int(size(a, 1), kind=8)*int(size(a, 2),&
         kind=8)*4_8], c_loc(__caf_buffer2), [4_8, 4_8*__caf_subscript4], 4_8, [__caf_subscript4, __caf_subscript5])
    end if
    e = real(0, kind=4)
    __libasr_created__subroutine_call_get_put => a(lbound(a, 1):ubound(a, 1), 1:5:2, 2)
    __libasr_created__subroutine_call_get_put1 => e(1:3:2, 1:7:3)
    call get_put(__libasr_created__subroutine_call_get_put, n, __libasr_created__subroutine_call_get_put1,&
         __cac_a__coarray_handle)
    __libasr_created__intrinsic_array_function_Any2 = Any(e(1:3:2, 1:7:3) /= m(1:3:2, 1:5:2, 2))
    if (__libasr_created__intrinsic_array_function_Any2) then
        call __module_4_prif_prif_error_stop(.false., 3)
    end if
    __libasr_created__intrinsic_array_function_Any3 = Any(e(2, lbound(e, 2):ubound(e, 2)) /= real(0, kind=4))
    if (__libasr_created__intrinsic_array_function_Any3) then
        call __module_4_prif_prif_error_stop(.false., 4)
    end if
end if
m(2, 2:5, 1:3:2) = c(1:4, 2:6:4)
m(2, 1:5:2, 2) = real(-1, kind=4)
call __module_4_prif_prif_sync_all()
if (me == n) then
    __libasr_created__intrinsic_array_function_Any4 = Any(a /= m)
    if (__libasr_created__intrinsic_array_function_Any4) then
        call __module_4_prif_prif_error_stop(.false., 5)
    end if
end if
call __module_4_prif_prif_sync_all()
if (me == 1) then
    print *, "ok"
end if
call __module_4_prif_prif_stop(.false.)

contains

subroutine __lfortran_global_init_coarray_strided_01()
    logical(4), save :: __lfortran_global_init_done = .false.
    if (.not. __lfortran_global_init_done) then
        __lfortran_global_init_done = .true.
        call __module_4_prif_prif_init()
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8*int(4, kind=8)*int(5, kind=8)*int(3,&
         kind=8), null(), __cac_a__coarray_handle, __cac_a__coarray_data)
        call c_f_pointer(__cac_a__coarray_data, a, [4, 5, 3], [1, 1, 1])
    end if
end subroutine __lfortran_global_init_coarray_strided_01

interface
    subroutine __module_4_prif_prif_alias_create(source_handle, alias_lcobounds, alias_ucobounds, data_pointer_offset,&
         alias_handle)
        type(prif_coarray_handle), intent(out) :: alias_handle
        integer(8), dimension(:), intent(in) :: alias_lcobounds
        integer(8), dimension(:), intent(in) :: alias_ucobounds
        integer(8), intent(in) :: data_pointer_offset
        type(prif_coarray_handle), intent(in) :: source_handle
    end subroutine __module_4_prif_prif_alias_create
end interface

interface
    subroutine __module_4_prif_prif_alias_destroy(alias_handle)
        type(prif_coarray_handle), intent(in) :: alias_handle
    end subroutine __module_4_prif_prif_alias_destroy
end interface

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

interface
    subroutine prif_local_data_pointer(coarray_handle, local_data) bind(c, name = "prif_local_data_pointer")
        type(prif_coarray_handle), intent(in), value :: coarray_handle
        type(c_ptr), intent(out) :: local_data
    end subroutine prif_local_data_pointer
end interface

end program coarray_strided_01
