program intrinsics_loc_01
    use iso_c_binding, only: c_ptr, c_null_ptr, c_f_pointer, c_intptr_t, c_loc
    implicit none

    type :: pair_t
        integer :: a
        integer :: b
    end type pair_t

    integer, target :: x
    integer, allocatable, target :: ax
    integer, target :: arr(4)
    integer, allocatable, target :: aarr(:)
    integer, pointer :: p_x, p_arr(:)
    type(pair_t), target :: obj
    type(pair_t), pointer :: p_obj
    character(len=4), target :: s
    type(c_ptr) :: ptr

    ! loc() returns a pointer-sized integer (c_intptr_t)
    if (kind(loc(x)) /= c_intptr_t) error stop 1

    ! Scalar: read and write through pointer obtained from transfer(loc(x), c_null_ptr)
    x = 42
    ptr = transfer(loc(x), c_null_ptr)
    call c_f_pointer(ptr, p_x)
    if (p_x /= 42) error stop 2
    p_x = 99
    if (x /= 99) error stop 3
    if (loc(p_x) /= loc(x)) error stop 4

    ! Allocatable scalar: address of allocated storage
    allocate(ax)
    ax = 123
    ptr = transfer(loc(ax), c_null_ptr)
    call c_f_pointer(ptr, p_x)
    if (p_x /= 123) error stop 5
    p_x = 456
    if (ax /= 456) error stop 6
    if (loc(p_x) /= loc(ax)) error stop 7
    deallocate(ax)

    ! Fixed-size array and array element
    arr = [10, 20, 30, 40]
    if (loc(arr) /= loc(arr(1))) error stop 8
    ptr = transfer(loc(arr), c_null_ptr)
    call c_f_pointer(ptr, p_arr, [4])
    if (p_arr(3) /= 30) error stop 9
    p_arr(3) = 33
    if (arr(3) /= 33) error stop 10

    ptr = transfer(loc(arr(2)), c_null_ptr)
    call c_f_pointer(ptr, p_x)
    if (p_x /= 20) error stop 11
    p_x = 22
    if (arr(2) /= 22) error stop 12

    ! Allocatable array
    allocate(aarr(3))
    aarr = [100, 200, 300]
    if (loc(aarr) /= loc(aarr(1))) error stop 13
    ptr = transfer(loc(aarr), c_null_ptr)
    call c_f_pointer(ptr, p_arr, [3])
    if (p_arr(2) /= 200) error stop 14
    p_arr(2) = 222
    if (aarr(2) /= 222) error stop 15
    if (loc(p_arr) /= loc(aarr)) error stop 16
    deallocate(aarr)

    ! Derived type and component
    obj%a = 5
    obj%b = 6
    ptr = transfer(loc(obj), c_null_ptr)
    call c_f_pointer(ptr, p_obj)
    if (p_obj%a /= 5 .or. p_obj%b /= 6) error stop 17
    p_obj%a = 55
    if (obj%a /= 55) error stop 18

    ptr = transfer(loc(obj%b), c_null_ptr)
    call c_f_pointer(ptr, p_x)
    if (p_x /= 6) error stop 19
    p_x = 66
    if (obj%b /= 66) error stop 20

    ! Character variable: matches c_loc
    s = "abcd"
    if (loc(s) /= transfer(c_loc(s), 0_c_intptr_t)) error stop 21

    print *, "ok"
end program intrinsics_loc_01
