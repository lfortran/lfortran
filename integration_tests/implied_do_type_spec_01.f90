! The items of an implied do loop are converted to the type-spec of the array
! constructor
module implied_do_type_spec_01_m
    implicit none
    integer :: i, j
    real, parameter :: p(3) = [real :: (i, i = 1, 3)]
    integer(8), parameter :: q(4) = [integer(8) :: 9, ((i*j, j = 1, i), i = 1, 2)]
    integer, save :: s(3) = [integer :: (i*1.75, i = 1, 3)]
    ! The bounds of the inner loop depend on the outer one
    real, parameter :: tri(*) = [real :: ((10*i + j, j = 1, i), i = 1, 3)]
    integer, parameter :: n_tri = size([real :: ((10*i + j, j = 1, i), i = 1, 3)])
    real, parameter :: twice(6) = 2*[real :: ((10*i + j, j = 1, i), i = 1, 3)]
end module

program implied_do_type_spec_01
    use implied_do_type_spec_01_m, only: p, q, s, tri, n_tri, twice
    implicit none
    integer :: i, j, n, calls
    integer :: v(4), m(2, 2), k(6)
    real :: x(3), y(4), r(3), w(8), c(6)
    real, allocatable :: a(:)
    real(8), allocatable :: b(:)

    n = 3
    calls = 0
    v = [1, 2, 3, 4]
    m = reshape(v, [2, 2])
    r = [10., 20., 30.]

    if (any(p /= [1., 2., 3.])) error stop 1
    if (any(q /= [9_8, 1_8, 2_8, 4_8])) error stop 2
    if (any(s /= [1, 3, 5])) error stop 3
    if (size(tri) /= 6) error stop 34
    if (any(tri /= [11., 21., 22., 31., 32., 33.])) error stop 35
    if (n_tri /= 6) error stop 36
    if (any(twice /= [22., 42., 44., 62., 64., 66.])) error stop 37

    x = [real :: (i, i = 1, 3)]
    if (any(x /= [1., 2., 3.])) error stop 4
    if (size([real :: (i, i = 1, 3)]) /= 3) error stop 5
    y = [real :: (i, 2*i, i = 1, 2)]
    if (any(y /= [1., 2., 2., 4.])) error stop 6

    ! Array items
    w = [real :: (v, i = 1, 2)]
    if (any(w /= [1., 2., 3., 4., 1., 2., 3., 4.])) error stop 7
    w = [real :: (m, i = 1, 2)]
    if (any(w /= [1., 2., 3., 4., 1., 2., 3., 4.])) error stop 8
    a = [real :: (v, i = 1, 2)]
    if (size(a) /= 8) error stop 9
    if (any(a /= w)) error stop 10
    b = [real(8) :: (v(i:i+1), i = 1, 3)]
    if (size(b) /= 6) error stop 11
    if (any(b /= [1d0, 2d0, 2d0, 3d0, 3d0, 4d0])) error stop 12

    ! Bounds known at run time, nested loops, other items
    a = [real :: ((10*i + j, j = 1, i), i = 1, n)]
    if (size(a) /= 6) error stop 13
    if (any(a /= [11., 21., 22., 31., 32., 33.])) error stop 14
    b = [real(8) :: 0, (i, i = 1, n), 7.5, (real(j), j = 1, 2)]
    if (size(b) /= 7) error stop 15
    if (any(b /= [0d0, 1d0, 2d0, 3d0, 7.5d0, 1d0, 2d0])) error stop 16
    a = [real :: (i, i = 1, n - 3)]
    if (size(a) /= 0) error stop 17

    ! Other conversions
    if (any([integer :: (r(i)/8, i = 1, n)] /= [1, 2, 3])) error stop 18
    if (any([integer(8) :: (i, i = 1, n)] /= [1_8, 2_8, 3_8])) error stop 19
    if (any([complex :: (i, i = 1, n)] /= [(1., 0.), (2., 0.), (3., 0.)])) error stop 20
    if (kind([integer(1) :: (i, i = 1, n)]) /= 1) error stop 21

    ! Items of different types
    a = [real :: (i, r(i), i = 1, 3)]
    if (size(a) /= 6) error stop 22
    if (any(a /= [1., 10., 2., 20., 3., 30.])) error stop 23

    ! Nested array constructors, whose size may depend on the loop
    a = [real :: ([(j, j = 1, i)], i = 1, n)]
    if (size(a) /= 6) error stop 27
    if (any(a /= [1., 1., 2., 1., 2., 3.])) error stop 28
    a = [real :: ([v(i), 2*i], r(i), i = 1, n)]
    if (size(a) /= 9) error stop 29
    if (any(a /= [1., 2., 10., 2., 4., 20., 3., 6., 30.])) error stop 30
    a = [real :: ([integer :: (r(j)/8, j = 1, i)], i = 1, n)]
    if (size(a) /= 6) error stop 31
    if (any(a /= [1., 1., 2., 1., 2., 3.])) error stop 32
    if (size([real :: ([(j, j = 1, i)], i = 1, n)]) /= 6) error stop 33

    ! Loops with a step, assigned to an array of a fixed size
    c = [real :: ([(10*i + j, j = 1, i)], i = 3, 1, -1)]
    if (any(c /= [31., 32., 33., 21., 22., 11.])) error stop 38
    c = [real :: (v(1:2), i = 1, 5, 2)]
    if (any(c /= [1., 2., 1., 2., 1., 2.])) error stop 39
    k = [(v(1:2), i = 1, 5, 2)]
    if (any(k /= [1, 2, 1, 2, 1, 2])) error stop 40
    k = [([i, 7], i = 3, 1, -1)]
    if (any(k /= [3, 7, 2, 7, 1, 7])) error stop 41

    ! As an argument, and an item that is a function reference
    if (total([real(8) :: (v(i), i = 1, n)]) /= 6d0) error stop 24
    a = [real :: (f(i), i = 1, n)]
    if (any(a /= [10., 20., 30.])) error stop 25
    if (calls /= 3) error stop 26
    print *, x, y, a
contains
    real(8) function total(t)
        real(8), intent(in) :: t(:)
        total = sum(t)
    end function

    integer function f(l)
        integer, intent(in) :: l
        calls = calls + 1
        f = 10*l
    end function
end program
