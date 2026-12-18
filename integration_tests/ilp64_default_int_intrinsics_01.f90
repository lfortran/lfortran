program ilp64_default_int_intrinsics_01
    implicit none
    double precision :: x
    character(len=10) :: s

    x = 42.7d0
    s = "hello     "

    if (kind(int(x)) /= 8) error stop 1
    if (int(x) /= 42) error stop 2
    if (kind(nint(x)) /= 8) error stop 3
    if (nint(x) /= 43) error stop 4
    if (kind(floor(x)) /= 8) error stop 5
    if (floor(x) /= 42) error stop 6
    if (kind(ceiling(x)) /= 8) error stop 7
    if (ceiling(x) /= 43) error stop 8
    if (kind(index(s, "l")) /= 8) error stop 9
    if (index(s, "l") /= 3) error stop 10
    if (kind(scan(s, "eo")) /= 8) error stop 11
    if (scan(s, "eo") /= 2) error stop 12
    if (kind(verify(s, "he")) /= 8) error stop 13
    if (verify(s, "he") /= 3) error stop 14

    ! Explicit kind=4 still overrides default integer kind
    if (kind(int(x, kind=4)) /= 4) error stop 15

    print *, "ok"
end program
