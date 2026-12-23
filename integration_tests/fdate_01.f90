! FDATE GNU extension intrinsic function and subroutine.
program fdate_01
    implicit none
    character(len=24) :: d1, d2, d3, buf
    character(len=32) :: d_long

    if (len(fdate()) /= 24) error stop 1

    d1 = fdate()
    call check_format(d1)

    write(buf, '(A)') fdate()
    call check_format(buf)

    call check_typed_intrinsic(d2)
    call check_format(d2)

    call fdate(d3)
    call check_format(d3)

    d_long = "XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX"
    call fdate(date=d_long)
    call check_format(d_long(1:24))
    if (d_long(25:32) /= "        ") error stop 2

    print *, "ok"
contains
    subroutine check_format(s)
        character(len=24), intent(in) :: s
        if (len_trim(s) /= 24) error stop 10
        if (s(4:4) /= " ") error stop 11
        if (s(8:8) /= " ") error stop 12
        if (s(11:11) /= " ") error stop 13
        if (s(14:14) /= ":") error stop 14
        if (s(17:17) /= ":") error stop 15
        if (s(20:20) /= " ") error stop 16
    end subroutine

    subroutine check_typed_intrinsic(s)
        character(len=24), intent(out) :: s
        character(len=24) :: fdate
        intrinsic :: fdate
        s = fdate()
    end subroutine
end program fdate_01
