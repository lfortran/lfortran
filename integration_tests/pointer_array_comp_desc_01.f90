program pointer_array_comp_desc_01
    use iso_c_binding, only: c_f_pointer, c_loc
    implicit none

    type w
        sequence
        integer, pointer :: p(:)
    end type

    integer(1), pointer :: buf1(:), buf2(:), buf3(:)
    type(w), pointer :: a1, a2, a3
    type(w) :: b
    integer, target :: arr(3) = [10, 20, 30]

    ! 1. DescriptorArray -> DescriptorArray into a null target descriptor
    allocate(buf1(608))
    buf1 = 0
    call c_f_pointer(c_loc(buf1), a1)
    b%p => arr
    call copy_desc_ptr(a1, b)
    call clobber_stack()
    if (size(a1%p) /= 3) error stop 1
    if (any(a1%p /= [10, 20, 30])) error stop 2

    ! 2. FixedSizeArray -> DescriptorArray into a null target descriptor
    allocate(buf2(608))
    buf2 = 0
    call c_f_pointer(c_loc(buf2), a2)
    call copy_fixed_ptr(a2, arr)
    call clobber_stack()
    if (size(a2%p) /= 3) error stop 3
    if (any(a2%p /= [10, 20, 30])) error stop 4

    ! 3. ArraySection -> DescriptorArray into a null target descriptor
    allocate(buf3(608))
    buf3 = 0
    call c_f_pointer(c_loc(buf3), a3)
    call copy_section_ptr(a3, arr)
    call clobber_stack()
    if (size(a3%p) /= 2) error stop 5
    if (any(a3%p /= [20, 30])) error stop 6

    deallocate(a1, a2, a3)
contains
    subroutine copy_desc_ptr(dst, src)
        type(w), intent(inout) :: dst
        type(w), intent(in) :: src
        dst%p => src%p
    end subroutine

    subroutine copy_fixed_ptr(dst, src)
        type(w), intent(inout) :: dst
        integer, target, intent(in) :: src(3)
        dst%p => src
    end subroutine

    subroutine copy_section_ptr(dst, src)
        type(w), intent(inout) :: dst
        integer, target, intent(in) :: src(3)
        dst%p => src(2:3)
    end subroutine

    subroutine clobber_stack()
        integer :: junk(200)
        junk = 999
        if (junk(1) == 0) print *, junk(200)
    end subroutine
end program
