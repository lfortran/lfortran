type :: __module_4_prif_prif_dummy_team_descriptor
end type __module_4_prif_prif_dummy_team_descriptor

type :: __module_4_prif_prif_team_type
    type(__module_4_prif_prif_dummy_team_descriptor), pointer :: info
end type __module_4_prif_prif_team_type

type, bind(c) :: prif_coarray_handle
    type(c_ptr) :: info
end type prif_coarray_handle

program coarray_internal_io_01
implicit none
integer(4), dimension(:), allocatable :: __caf_buffer
integer(4) :: __caf_buffer1
character(len=8, kind=1) :: __caf_buffer2
integer(4) :: __caf_image
integer(4) :: __caf_image1
integer(4) :: __caf_image2
integer(8) :: __caf_subscript
integer(4), dimension(:), pointer :: a
character(len=8, kind=1), pointer :: c
character(len=0, kind=1) :: lfortran_iomsg
integer(4) :: n
integer(4), pointer :: s
character(len=20, kind=1) :: str
call __module_4_prif_prif_init()
call __module_4_prif_prif_this_image_no_coarray(this_image=__lfortran_caf_initial_image_index)
call __module_4_prif_prif_sync_all()
n = lcompilers_prif_num_images()
a = 0
s = 0
c = "-"
call __module_4_prif_prif_sync_all()
str = "31 32"
__caf_subscript = ((int(4, kind=8) - int(3, kind=8) + int(1, kind=8))/int(1, kind=8) > 0_8 ? (int(4, kind=8) - int(3,&
         kind=8) + int(1, kind=8))/int(1, kind=8) : 0_8)
call __module_4_prif_prif_initial_team_index(__cac_a__coarray_handle, [int(n, kind=8)], __caf_image)
deallocate(__caf_buffer) ! Implicit deallocate
allocate(__caf_buffer(int(__caf_subscript, kind=4)))
if (__caf_subscript > 0_8) then
    call __module_4_prif_prif_get_strided(__caf_image, __cac_a__coarray_handle, 0_8 + (int(3, kind=8) - int(lbound(a, 1),&
         kind=8))*1_8*4_8, [int(1, kind=8)*1_8*4_8], c_loc(__caf_buffer), [4_8], 4_8, [__caf_subscript])
end if
read(str, *) __caf_buffer
if (__caf_subscript > 0_8) then
    call __module_4_prif_prif_put_strided(__caf_image, __cac_a__coarray_handle, 0_8 + (int(3, kind=8) - int(lbound(a, 1),&
         kind=8))*1_8*4_8, [int(1, kind=8)*1_8*4_8], c_loc(__caf_buffer), [4_8], 4_8, [__caf_subscript])
end if
str = "7"
call __module_4_prif_prif_initial_team_index(__cac_s__coarray_handle, [int(n, kind=8)], __caf_image1)
call __module_4_prif_prif_get(__caf_image1, __cac_s__coarray_handle, 0_8, c_loc(__caf_buffer1), 4_8)
read(str, *) __caf_buffer1
call __module_4_prif_prif_put(__caf_image1, __cac_s__coarray_handle, 0_8, c_loc(__caf_buffer1), 4_8)
call __module_4_prif_prif_initial_team_index(__cac_c__coarray_handle, [int(n, kind=8)], __caf_image2)
call __module_4_prif_prif_get(__caf_image2, __cac_c__coarray_handle, 0_8, c_loc(__caf_buffer2), 8_8)
write(__caf_buffer2, "(a)", iomsg=lfortran_iomsg) "hi"
call __module_4_prif_prif_put(__caf_image2, __cac_c__coarray_handle, 0_8, c_loc(__caf_buffer2), 8_8)
call __module_4_prif_prif_sync_all()
print *, a, s, c
call __module_4_prif_prif_stop(.false.)

contains

subroutine __lfortran_global_init_coarray_internal_io_01()
    logical(4), save :: __lfortran_global_init_done = .false.
    if (.not. __lfortran_global_init_done) then
        __lfortran_global_init_done = .true.
        call __module_4_prif_prif_init()
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8*int(4, kind=8), null(),&
         __cac_a__coarray_handle, __cac_a__coarray_data)
        call c_f_pointer(__cac_a__coarray_data, a, [4], [1])
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 8_8, null(), __cac_c__coarray_handle,&
         __cac_c__coarray_data)
        call c_f_pointer(__cac_c__coarray_data, c)
        call __module_4_prif_prif_allocate_coarray([1_8], [integer(8) :: ], 4_8, null(), __cac_s__coarray_handle,&
         __cac_s__coarray_data)
        call c_f_pointer(__cac_s__coarray_data, s)
    end if
end subroutine __lfortran_global_init_coarray_internal_io_01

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
    subroutine __module_4_prif_prif_num_images(num_images)
        integer(4), intent(out) :: num_images
    end subroutine __module_4_prif_prif_num_images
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

integer(4) function lcompilers_prif_num_images()
    call __module_4_prif_prif_num_images(lcompilers_prif_num_images)
end function lcompilers_prif_num_images

interface
    subroutine prif_coarray_cleanup_interface(handle) bind(c)
        type(prif_coarray_handle), intent(in), value :: handle
    end subroutine prif_coarray_cleanup_interface
end interface

end program coarray_internal_io_01
