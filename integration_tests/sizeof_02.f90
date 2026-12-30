program sizeof_02
    use, intrinsic :: iso_c_binding, only: c_int, c_char, c_double, c_sizeof
    implicit none

    type :: pointy_t
        integer(c_int), pointer :: i => null()
        character(:, c_char), pointer :: text => null()
    end type pointy_t

    type :: with_char_t
        integer(c_int) :: n = 0
        character(len=30) :: label = ""
    end type with_char_t

    type :: base_t
        integer(c_int) :: a = 0
        real(c_double) :: b = 0.0_c_double
    end type base_t

    type, extends(base_t) :: child_t
        integer(c_int) :: c = 0
    end type child_t

    type, bind(c) :: bindc_t
        integer(c_int) :: x
        character(kind=c_char) :: ch(4)
    end type bindc_t

    type(pointy_t), target :: p_arr(3)
    type(pointy_t), allocatable :: p_alloc(:)
    type(with_char_t), target :: w_arr(2)
    type(child_t), target :: c_arr(2)
    type(bindc_t) :: b_arr(3)
    type(bindc_t), allocatable :: b_alloc(:)
    integer(8) :: sz, stride, ss

    ! Derived type with deferred-length character pointer component
    sz = sizeof(p_arr(1))
    stride = loc(p_arr(2)) - loc(p_arr(1))
    ss = storage_size(p_arr(1)) / 8
    if (sz /= stride) error stop 1
    if (sz /= ss) error stop 2
    if (sizeof(p_arr) /= 3_8 * sz) error stop 3

    allocate(p_alloc(4))
    if (sizeof(p_alloc) /= 4_8 * sz) error stop 4
    deallocate(p_alloc)

    ! Derived type with fixed-length character component (non-bind(C))
    sz = sizeof(w_arr(1))
    stride = loc(w_arr(2)) - loc(w_arr(1))
    ss = storage_size(w_arr(1)) / 8
    if (sz /= stride) error stop 5
    if (sz /= ss) error stop 6
    if (sizeof(w_arr) /= 2_8 * sz) error stop 7

    ! Extended derived type (inherited components)
    sz = sizeof(c_arr(1))
    stride = loc(c_arr(2)) - loc(c_arr(1))
    ss = storage_size(c_arr(1)) / 8
    if (sz /= stride) error stop 8
    if (sz /= ss) error stop 9
    if (sizeof(c_arr) /= 2_8 * sz) error stop 10

    ! bind(C) derived type with c_sizeof
    if (c_sizeof(b_arr(1)) /= 8) error stop 11
    if (c_sizeof(b_arr) /= 24) error stop 12
    allocate(b_alloc(5))
    if (c_sizeof(b_alloc) /= 40) error stop 13
    deallocate(b_alloc)
end program sizeof_02
