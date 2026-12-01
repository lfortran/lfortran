! EQUIVALENCE chains through arrays of different element sizes and through
! scalars share one storage block (#17261)
program equivalence_52
    implicit none
    integer(8) :: b(4), b2(4), b3(4)
    integer(4) :: c(12), x(2), c2(12), x2(2), y(8)
    complex :: z(3)
    real :: r(4), s(8)
    character(len=2) :: ca(4)
    character(len=4) :: cb(2)
    character(len=1) :: cc(10)
    integer :: a(2), d(6), e(2), f(4), k, m, i
    integer :: g(2), h(6), n, p(2), q(6), n2
    integer :: ga(3), gb(5), k3, m3
    equivalence (b(2), x(1)), (c, b)
    equivalence (b2(2), x2(1)), (c2(3), b2(1))
    equivalence (b3(2), y(3))
    equivalence (z(2), r(1)), (s(3), r(1))
    equivalence (ca(1), cb(1)), (cb(2), cc(5))
    equivalence (k, a(2)), (a(1), d(3))
    equivalence (e(1), f(2)), (m, e)
    equivalence (n, g(1)), (n, h(3))
    equivalence (p(1), n2), (q(3), n2)
    equivalence (k3, m3), (k3, ga(2)), (ga(1), gb(2))

    c = [(i, i = 1, 12)]
    if (x(1) /= 3 .or. x(2) /= 4) error stop 1
    c2 = [(i, i = 1, 12)]
    if (x2(1) /= 5 .or. x2(2) /= 6) error stop 2
    b3 = [(int(i, 8), i = 1, 4)]
    if (y(1) /= 1 .or. y(3) /= 2 .or. y(5) /= 3) error stop 3

    s = [(real(i), i = 1, 8)]
    if (z(1) /= (1.0, 2.0) .or. z(3) /= (5.0, 6.0)) error stop 4
    if (r(1) /= 3.0 .or. r(4) /= 6.0) error stop 5

    do i = 1, 10
        cc(i) = achar(iachar('a') + i - 1)
    end do
    if (ca(2) /= 'cd' .or. cb(2) /= 'efgh') error stop 6

    d = [(i, i = 1, 6)]
    if (k /= 4 .or. a(1) /= 3) error stop 7
    k = 40
    if (d(4) /= 40) error stop 8

    f = [(i, i = 1, 4)]
    if (m /= 2 .or. e(2) /= 3) error stop 9

    h = [(i, i = 1, 6)]
    if (n /= 3 .or. g(2) /= 4) error stop 10
    q = [(i, i = 1, 6)]
    if (n2 /= 3 .or. p(2) /= 4) error stop 11
    gb = [(i, i = 1, 5)]
    if (k3 /= 3 .or. m3 /= 3 .or. ga(1) /= 2) error stop 12

    print *, "OK"
end program
