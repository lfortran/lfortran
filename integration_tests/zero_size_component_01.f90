module zero_size_component_01_m
    ! The size of derived types with an array component of constant shape
    ! without elements: it takes no storage, but it can add padding
    implicit none
    type :: leading_t
        integer :: z(0)
        real(8) :: x(2)
    end type
    type :: between_t
        integer(1) :: a
        integer(1) :: z(3, 0)
        integer(1) :: b
    end type
    type :: aligned_t
        integer(1) :: a
        real(8) :: z(5:1)
        integer(1) :: b
    end type
    type :: only_t
        integer :: z(0)
    end type
    type, extends(only_t) :: child_t
        real(8) :: d
    end type
    type :: nested_t
        integer(4) :: a
        type(only_t) :: o(3)
        type(leading_t) :: z(0)
        integer(4) :: b
    end type
end module

program zero_size_component_01
    use, intrinsic :: iso_c_binding, only: c_loc, c_intptr_t, c_ptr
    use zero_size_component_01_m
    implicit none
    type(leading_t), target :: l(2)
    type(between_t), target :: m(3)
    type(aligned_t), target :: g(2)
    type(only_t) :: o(2)
    type(child_t), target :: c(2)
    type(nested_t), target :: n(2)
    type(leading_t), allocatable :: w(:)
    class(*), allocatable :: poly
    integer(1) :: b(6)
    real(8) :: x(4)
    integer :: i

    ! The size is the distance of two array elements
    if (sizeof(l(1)) /= 16 .or. sizeof(l) /= 32 .or. storage_size(l) /= 128) error stop 1
    if (address(c_loc(l(2))) - address(c_loc(l(1))) /= 16) error stop 2
    if (sizeof(m(1)) /= 2 .or. sizeof(m) /= 6 .or. storage_size(m) /= 16) error stop 3
    if (address(c_loc(m(2))) - address(c_loc(m(1))) /= 2) error stop 4
    if (sizeof(g(1)) /= 16 .or. sizeof(g) /= 32 .or. storage_size(g) /= 128) error stop 5
    if (address(c_loc(g(2))) - address(c_loc(g(1))) /= 16) error stop 6
    if (sizeof(c(1)) /= 8 .or. sizeof(c) /= 16 .or. storage_size(c) /= 64) error stop 7
    if (address(c_loc(c(2))) - address(c_loc(c(1))) /= 8) error stop 8
    if (sizeof(n) /= 2*sizeof(n(1)) .or. storage_size(n) /= 8*sizeof(n(1))) error stop 9
    if (address(c_loc(n(2))) - address(c_loc(n(1))) /= sizeof(n(1))) error stop 10
    if (sizeof(o) /= 0 .or. storage_size(o) /= 0) error stop 11

    ! The dynamic type
    allocate(leading_t :: poly)
    if (storage_size(poly) /= 128) error stop 12

    ! transfer from these types
    l(1)%x = [1.5d0, 2.5d0]
    l(2)%x = [3.5d0, 4.5d0]
    if (size(transfer(l, [0d0])) /= 4) error stop 21
    if (any(transfer(l, [0d0]) /= [1.5d0, 2.5d0, 3.5d0, 4.5d0])) error stop 22
    x = transfer(l, x)
    if (any(x /= [1.5d0, 2.5d0, 3.5d0, 4.5d0])) error stop 23
    if (any(transfer(l(2), [0d0]) /= [3.5d0, 4.5d0])) error stop 24
    do i = 1, 3
        m(i)%a = int(2*i - 1, 1)
        m(i)%b = int(2*i, 1)
    end do
    b = transfer(m, b)
    if (any(b /= [1, 2, 3, 4, 5, 6])) error stop 25
    if (size(transfer(m(2:i - 1), [0_1])) /= 4) error stop 26
    c(1)%d = 5d0
    c(2)%d = 6d0
    if (any(transfer(c, [0d0]) /= [5d0, 6d0])) error stop 27

    ! transfer to these types
    l = transfer([5d0, 6d0, 7d0, 8d0], l)
    if (any(l(1)%x /= [5d0, 6d0])) error stop 31
    if (any(l(2)%x /= [7d0, 8d0])) error stop 32
    allocate(w(2))
    w = transfer(x, w)
    if (size(w) /= 2) error stop 33
    if (any(w(2)%x /= [3.5d0, 4.5d0])) error stop 34
    m = transfer([11_1, 12_1, 13_1, 14_1, 15_1, 16_1], m)
    if (any(m%a /= [11, 13, 15])) error stop 35
    if (any(m%b /= [12, 14, 16])) error stop 36
    print *, "ok"

contains

    integer(c_intptr_t) function address(p)
        type(c_ptr), intent(in) :: p
        address = transfer(p, address)
    end function

end program
