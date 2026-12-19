program ilp64_string_search_back_01
    implicit none
    character(len=12) :: s
    logical :: bk
    integer :: i1, i2, i3

    if (kind(bk) /= 8) error stop 1
    s = "abracadabra "
    bk = .true.

    i1 = index(s, "a", back=bk)
    if (i1 /= 11) error stop 2

    i2 = scan(s, "br", back=bk)
    if (i2 /= 10) error stop 3

    i3 = verify(s, " a", back=bk)
    if (i3 /= 10) error stop 4

    bk = .false.
    if (index(s, "a", back=bk) /= 1) error stop 5
    if (scan(s, "br", back=bk) /= 2) error stop 6
    if (verify(s, " a", back=bk) /= 2) error stop 7

    print *, "ok"
end program
