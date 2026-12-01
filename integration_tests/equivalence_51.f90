! An array joined to one array by an EQUIVALENCE set and to another array by
! a later set shares one storage block with both (#17261)
program equivalence_51
    implicit none
    real :: head(3), body(4), tail(6)
    real :: head2(3), body2(4), tail2(6)
    integer :: a(2), b(3), c(4), d(8), i
    integer :: m1(2,2), m2(2,3), m3(3,3)
    real :: head3(3), body3(4), tail3(6)
    real :: head4(3), body4(4), tail4(6)
    integer :: w1(3), w2(3), w3(3)
    integer :: ih(2), ib(4), it(6)
    real :: rr(6)
    equivalence (head(1), body(2)), (body(1), tail(1))
    equivalence (body2(1), tail2(1)), (head2(1), body2(2))
    equivalence (a(1), b(2))
    equivalence (b(1), c(2))
    equivalence (c(1), d(3))
    equivalence (m1(1,1), m2(2,1)), (m2(1,1), m3(1,1))
    equivalence (head3(1), body3(2)), (body3, tail3)
    equivalence (body4, tail4), (head4(1), body4(2))
    equivalence (w1, w2), (w2, w3)
    equivalence (ih(1), ib(2)), (ib(1), it(1)), (rr(1), it(1))

    tail = 0.0
    body(2) = 5.0
    head(3) = 7.0
    if (head(1) /= 5.0) error stop 1
    if (tail(2) /= 5.0) error stop 2
    if (tail(4) /= 7.0 .or. body(4) /= 7.0) error stop 3

    tail2 = 0.0
    body2(2) = 5.0
    head2(3) = 7.0
    if (head2(1) /= 5.0) error stop 4
    if (tail2(2) /= 5.0) error stop 5
    if (tail2(4) /= 7.0 .or. body2(4) /= 7.0) error stop 6

    d = [(i, i = 1, 8)]
    if (c(1) /= 3 .or. b(1) /= 4) error stop 7
    if (a(1) /= 5 .or. a(2) /= 6) error stop 8
    a(2) = 60
    if (d(6) /= 60 .or. b(3) /= 60 .or. c(4) /= 60) error stop 9

    m3 = reshape([(i, i = 1, 9)], [3, 3])
    if (m2(2,1) /= 2) error stop 10
    if (m1(1,1) /= 2 .or. m1(2,2) /= 5) error stop 11
    m1(2,1) = 30
    if (m3(3,1) /= 30 .or. m2(1,2) /= 30) error stop 12

    tail3 = 0.0
    body3(2) = 5.0
    if (head3(1) /= 5.0 .or. tail3(2) /= 5.0) error stop 13
    tail4 = 0.0
    body4(2) = 5.0
    if (head4(1) /= 5.0 .or. tail4(2) /= 5.0) error stop 14

    w3 = [1, 2, 3]
    if (w1(2) /= 2 .or. w2(3) /= 3) error stop 15
    w1(1) = 10
    if (w3(1) /= 10) error stop 16

    it = 0
    ib(2) = 5
    if (ih(1) /= 5 .or. it(2) /= 5) error stop 17
    rr(3) = 1.0
    if (ih(2) /= transfer(1.0, 0)) error stop 18

    print *, "OK"
end program
