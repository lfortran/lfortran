! Regression test for #21359 and #17272:
! Inline DescriptorArray layout for pointer/allocatable array components.
! Associating a pointer array component inside a zero-initialized stack or
! C-owned buffer must not allocate a heap descriptor or leak memory, even
! without nullify() or deallocate().
program pointer_array_comp_desc_inline_01
    use iso_c_binding, only: c_loc, c_f_pointer
    implicit none

    type :: box_t
        integer, pointer :: p(:) => null()
    end type

    type :: alloc_box_t
        integer, allocatable :: a(:)
    end type

    integer(1), target :: buf1(608), buf2(608), buf3(608)
    integer(1), target :: buf4(608), buf5(608), buf6(608)
    type(box_t), pointer :: a, b, c
    integer, target :: fixed_arr(4)
    integer, allocatable, target :: desc_arr(:)
    type(alloc_box_t) :: ab
    integer :: i

    fixed_arr = [10, 20, 30, 40]
    allocate(desc_arr(3))
    desc_arr = [100, 200, 300]

    ! 1. DescriptorArray, FixedSizeArray, ArraySection WITHOUT nullify()
    buf1 = 0
    call c_f_pointer(c_loc(buf1), a)
    if (associated(a%p)) error stop 1
    a%p => desc_arr
    if (.not. associated(a%p)) error stop 2
    if (size(a%p) /= 3) error stop 3
    if (any(a%p /= [100, 200, 300])) error stop 4

    buf2 = 0
    call c_f_pointer(c_loc(buf2), b)
    if (associated(b%p)) error stop 5
    b%p => fixed_arr
    if (.not. associated(b%p)) error stop 6
    if (size(b%p) /= 4) error stop 7
    if (any(b%p /= [10, 20, 30, 40])) error stop 8

    buf3 = 0
    call c_f_pointer(c_loc(buf3), c)
    if (associated(c%p)) error stop 9
    c%p => fixed_arr(2:4)
    if (.not. associated(c%p)) error stop 10
    if (size(c%p) /= 3) error stop 11
    if (any(c%p /= [20, 30, 40])) error stop 12

    ! 2. Same with nullify() and re-association
    buf4 = 0
    call c_f_pointer(c_loc(buf4), a)
    a%p => desc_arr
    if (any(a%p /= [100, 200, 300])) error stop 13
    nullify(a%p)
    if (associated(a%p)) error stop 14

    buf5 = 0
    call c_f_pointer(c_loc(buf5), b)
    b%p => fixed_arr
    if (any(b%p /= [10, 20, 30, 40])) error stop 15
    nullify(b%p)
    if (associated(b%p)) error stop 16

    buf6 = 0
    call c_f_pointer(c_loc(buf6), c)
    c%p => fixed_arr(1:3:2)
    if (size(c%p) /= 2) error stop 17
    if (any(c%p /= [10, 30])) error stop 18
    nullify(c%p)
    if (associated(c%p)) error stop 19

    ! 3. Inline allocatable array component (#17272)
    if (allocated(ab%a)) error stop 20
    allocate(ab%a(5))
    do i = 1, 5
        ab%a(i) = i * 3
    end do
    if (.not. allocated(ab%a)) error stop 21
    if (size(ab%a) /= 5) error stop 22
    if (any(ab%a /= [3, 6, 9, 12, 15])) error stop 23
    deallocate(ab%a)
    if (allocated(ab%a)) error stop 24

    deallocate(desc_arr)
    print *, "ok"
end program pointer_array_comp_desc_inline_01
