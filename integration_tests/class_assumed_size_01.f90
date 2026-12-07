! Passing arrays of concrete or polymorphic derived types (including rank-2
! actuals and extended types) to polymorphic assumed-size dummies `class(t) :: x(*)`
! and `class(t) :: y(2, *)` via sequence association (F2018 15.5.2.11).
program class_assumed_size_01
    implicit none
    type :: t
        integer :: v = 0
    end type
    type, extends(t) :: e
        integer :: w = 0
    end type

    type(t) :: a(2, 2), f(4)
    type(e) :: b(2, 2)
    type(t), allocatable :: c(:, :)
    class(t), allocatable :: d(:, :)
    integer :: i

    a = reshape([(t(i), i = 1, 4)], [2, 2])
    if (get_kth(a, 1) /= 1) error stop 1
    if (get_kth(a, 2) /= 2) error stop 2
    if (get_kth(a, 3) /= 3) error stop 3
    if (get_kth(a, 4) /= 4) error stop 4

    b = reshape([(e(10 * i, 100 * i), i = 1, 4)], [2, 2])
    if (get_kth(b, 1) /= 10) error stop 5
    if (get_kth(b, 4) /= 40) error stop 6

    allocate(c(2, 2))
    c = reshape([(t(20 + i), i = 1, 4)], [2, 2])
    if (get_kth(c, 4) /= 24) error stop 7

    allocate(e :: d(2, 2))
    d(1, 1)%v = 31
    d(2, 1)%v = 32
    d(1, 2)%v = 33
    d(2, 2)%v = 34
    if (get_kth(d, 4) /= 34) error stop 8

    f = [(t(40 + i), i = 1, 4)]
    if (get_2d(f, 2, 2) /= 44) error stop 9

    print *, "ok"
contains
    integer function get_kth(x, k) result(r)
        class(t), intent(in) :: x(*)
        integer, intent(in) :: k
        r = x(k)%v
    end function

    integer function get_2d(y, i, j) result(r)
        class(t), intent(in) :: y(2, *)
        integer, intent(in) :: i, j
        r = y(i, j)%v
    end function
end program
