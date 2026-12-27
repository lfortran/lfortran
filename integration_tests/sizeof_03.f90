! sizeof and c_sizeof of objects without any storage: arrays of constant shape
! without elements and characters of length zero
program sizeof_03
    use, intrinsic :: iso_c_binding, only: c_int, c_sizeof
    implicit none
    type :: pair_t
        integer :: i
        real :: x
    end type
    integer, parameter :: m = 0
    integer(c_int) :: a(0), b(3, m), c(5:1), d(5:1, 5:1)
    integer, parameter :: none(0) = [integer ::]
    type(pair_t) :: pairs(m)
    character(4) :: names(0), four(2)
    character(m) :: s, t(3)
    character(m), allocatable :: u(:)
    integer :: n

    n = 2
    allocate(u(n))

    if (sizeof(a) /= 0) error stop 1
    if (sizeof(b) /= 0) error stop 2
    if (sizeof(c) /= 0) error stop 3
    if (sizeof(d) /= 0) error stop 4
    if (sizeof(none) /= 0) error stop 5
    if (sizeof([integer ::]) /= 0) error stop 6
    if (sizeof(pairs) /= 0) error stop 7
    if (sizeof(names) /= 0) error stop 8
    if (c_sizeof(a) /= 0) error stop 9
    if (c_sizeof(b) /= 0) error stop 10

    if (sizeof(s) /= 0) error stop 11
    if (sizeof('') /= 0) error stop 12
    if (sizeof(t) /= 0) error stop 13
    if (sizeof(t(1:n)) /= 0) error stop 14
    if (sizeof(u) /= 0) error stop 15

    ! With a run-time shape, or with elements
    if (sizeof(a(1:n - 2)) /= 0) error stop 16
    if (sizeof(b(:, 1:0)) /= 0) error stop 17
    if (sizeof(four) /= 8) error stop 18
    if (sizeof(four(1:n - 1)) /= 4) error stop 19
    if (sizeof(four(2:1)) /= 0) error stop 20
    print *, "ok"
end program
