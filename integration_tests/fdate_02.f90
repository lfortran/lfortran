! FDATE GNU extension intrinsic declared with a type statement (no INTRINSIC attribute).
program fdate_02
    implicit none
    character(len=24) :: fdate
    character(len=24) :: d, buf

    d = fdate()
    if (len_trim(d) /= 24) error stop 1
    if (d(14:14) /= ":" .or. d(17:17) /= ":") error stop 2

    write(buf, '(A)') fdate()
    if (len_trim(buf) /= 24) error stop 3
    if (buf(14:14) /= ":" .or. buf(17:17) /= ":") error stop 4

    print *, "ok"
end program fdate_02
