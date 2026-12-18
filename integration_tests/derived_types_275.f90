! A component of an element or section of a derived-type named constant
! selected by a variable subscript is not a constant: it must be read from
! the selected element(s), not from the whole array (#20862).
program derived_types_275
    implicit none
    type :: t
        integer :: x
        integer :: c(2)
    end type
    type(t), parameter :: s(3) = [t(1, [1, 2]), t(2, [3, 4]), t(3, [5, 6])]
    type(t), parameter :: w(3) = t(7, [8, 9])
    type(t) :: v(3)
    integer :: k, n, b(3), c(2)

    k = 2
    n = 3
    if (sum(s(k)%c) /= 7) error stop 1
    if (product(s(k)%c) /= 12) error stop 2
    if (maxval(s(k)%c) /= 4) error stop 3
    if (minval(s(k)%c) /= 3) error stop 4
    if (size(s(k)%c) /= 2) error stop 5
    c = s(k)%c
    if (any(c /= [3, 4])) error stop 6
    if (s(k)%x /= 2) error stop 7
    if (sum(s(k:n)%x) /= 5) error stop 8
    if (sum(s(1:k)%x) /= 3 .or. size(s(1:k)%x) /= 2) error stop 14
    if (any([(sum(s(k)%c), k = 1, 3)] /= [3, 7, 11])) error stop 9
    do k = 1, 3
        b(k) = sum(s(k)%c)
    end do
    if (any(b /= [3, 7, 11])) error stop 10

    k = 2
    v = s
    if (sum(v(k)%c) /= 7) error stop 11
    if (sum(s(k)%c(:)) /= 7) error stop 12
    if (sum(s(2)%c) /= 7) error stop 13

    ! every element of w has the same value
    if (w(k)%x /= 7 .or. sum(w(k)%c) /= 17) error stop 15
    if (sum(w(1:k)%x) /= 14 .or. size(w(1:k)%x) /= 2) error stop 16
    print *, "ok"
end program
