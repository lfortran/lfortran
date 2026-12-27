module empty_type_size_01_m
    ! The size of derived types without components, and of types that extend
    ! or contain one: they take no storage, neither alone nor in another type
    implicit none
    type :: empty_t
    end type
    type, extends(empty_t) :: empty_child_t
    end type
    type, extends(empty_t) :: value_t
        real(8) :: d
    end type
    type, extends(empty_child_t) :: count_t
        integer :: i
    end type
    type, extends(count_t) :: count_child_t
    end type
    type :: between_t
        integer(1) :: a
        type(empty_t) :: e
        integer(1) :: b
    end type
    type :: between_array_t
        integer(1) :: a
        type(empty_t) :: e(3)
        integer(1) :: b
    end type
    type :: only_empty_t
        type(empty_child_t) :: e
    end type
    type :: nested_t
        type(between_t) :: m(4)
        type(value_t) :: v
    end type
end module

program empty_type_size_01
    use, intrinsic :: iso_c_binding, only: c_loc, c_intptr_t
    use empty_type_size_01_m
    implicit none
    type(empty_t) :: z, za(3)
    type(empty_child_t) :: zc
    type(only_empty_t) :: zo(2)
    type(empty_t), allocatable :: zd(:)
    type(value_t), target :: v(2)
    type(value_t), allocatable :: w(:)
    type(count_t), target :: c(2)
    type(count_child_t), target :: cc(2)
    type(between_t), target :: m(3)
    type(between_array_t), target :: ma(2)
    type(nested_t), target :: n(2)
    class(empty_t), allocatable :: poly
    integer(1), allocatable :: bytes(:)
    integer(1) :: b(6)
    real(8) :: x(2)
    integer :: i, k

    k = 3
    allocate(zd(k))

    ! No storage at all
    if (storage_size(z) /= 0) error stop 1
    if (storage_size(za) /= 0) error stop 2
    if (storage_size(zc) /= 0) error stop 3
    if (storage_size(zo) /= 0) error stop 4
    if (sizeof(z) /= 0) error stop 5
    if (sizeof(za) /= 0) error stop 6
    if (sizeof(zc) /= 0) error stop 7
    if (sizeof(zo) /= 0) error stop 8
    if (sizeof(zd) /= 0) error stop 9

    ! The size is the distance of two array elements
    if (sizeof(v(1)) /= 8 .or. sizeof(v) /= 16 .or. storage_size(v) /= 64) error stop 11
    if (distance(address(c_loc(v(1))), address(c_loc(v(2)))) /= sizeof(v(1))) error stop 12
    if (sizeof(c(1)) /= 4 .or. sizeof(c) /= 8 .or. storage_size(c) /= 32) error stop 13
    if (distance(address(c_loc(c(1))), address(c_loc(c(2)))) /= sizeof(c(1))) error stop 14
    if (sizeof(cc(1)) /= 4 .or. sizeof(cc) /= 8 .or. storage_size(cc) /= 32) error stop 15
    if (distance(address(c_loc(cc(1))), address(c_loc(cc(2)))) /= sizeof(cc(1))) error stop 16
    if (sizeof(m(1)) /= 2 .or. sizeof(m) /= 6 .or. storage_size(m) /= 16) error stop 17
    if (distance(address(c_loc(m(1))), address(c_loc(m(2)))) /= sizeof(m(1))) error stop 18
    if (sizeof(ma(1)) /= 2 .or. sizeof(ma) /= 4 .or. storage_size(ma) /= 16) error stop 19
    if (distance(address(c_loc(ma(1))), address(c_loc(ma(2)))) /= sizeof(ma(1))) error stop 20
    if (sizeof(n(1)) /= 16 .or. sizeof(n) /= 32 .or. storage_size(n) /= 128) error stop 21
    if (distance(address(c_loc(n(1))), address(c_loc(n(2)))) /= sizeof(n(1))) error stop 22

    ! The dynamic type
    allocate(empty_t :: poly)
    if (storage_size(poly) /= 0) error stop 25
    deallocate(poly)
    allocate(value_t :: poly)
    if (storage_size(poly) /= 64) error stop 26

    ! transfer from these types
    v(1)%d = 1.5d0
    v(2)%d = 2.5d0
    if (size(transfer(v, [0d0])) /= 2) error stop 31
    if (any(transfer(v, [0d0]) /= [1.5d0, 2.5d0])) error stop 32
    x = transfer(v, x)
    if (any(x /= [1.5d0, 2.5d0])) error stop 33
    if (transfer(v(2), 0d0) /= 2.5d0) error stop 34
    do i = 1, 3
        m(i)%a = int(2*i - 1, 1)
        m(i)%b = int(2*i, 1)
    end do
    if (size(transfer(m, [0_1])) /= 6) error stop 35
    b = transfer(m, b)
    if (any(b /= [1, 2, 3, 4, 5, 6])) error stop 36
    allocate(bytes(2*(k - 1)))
    bytes = transfer(m(2:k), [0_1])
    if (any(bytes /= [3, 4, 5, 6])) error stop 37
    if (any(transfer(m(2), [0_1]) /= [3, 4])) error stop 38

    ! transfer to these types
    v = transfer([3d0, 4d0], v)
    if (v(1)%d /= 3d0 .or. v(2)%d /= 4d0) error stop 41
    allocate(w(3))
    w = transfer([5d0, 6d0, 7d0], w)
    if (size(w) /= 3) error stop 42
    if (any(w%d /= [5d0, 6d0, 7d0])) error stop 43
    v(1) = transfer(8d0, v(1))
    if (v(1)%d /= 8d0) error stop 44
    m = transfer([11_1, 12_1, 13_1, 14_1, 15_1, 16_1], m)
    if (any(m%a /= [11, 13, 15])) error stop 45
    if (any(m%b /= [12, 14, 16])) error stop 46

    ! transfer without any storage
    if (size(transfer(z, [0])) /= 0) error stop 51
    if (size(transfer(za, [0])) /= 0) error stop 52
    if (size(transfer(zd, [0])) /= 0) error stop 53
    if (size(transfer(zd, za, 2)) /= 2) error stop 55
    print *, "ok"

contains

    integer(c_intptr_t) function address(p)
        use, intrinsic :: iso_c_binding, only: c_ptr
        type(c_ptr), intent(in) :: p
        address = transfer(p, address)
    end function

    integer(c_intptr_t) function distance(a1, a2)
        integer(c_intptr_t), intent(in) :: a1, a2
        distance = a2 - a1
    end function

end program
