! A WRITE past the end of an internal file is an error, so ERR= is taken.
! GFortran reports an end-of-file condition and stops.
program write_err_label_02
    implicit none
    character(4) :: line, lines(2)
    integer :: jumps, status

    jumps = 0

    write(line, "(i3/i3)", err=10) 1, 2
    error stop 1
10  jumps = jumps + 1

    write(line, "(i6)", err=20) 123456
    error stop 2
20  jumps = jumps + 1

    status = 0
    write(lines, "(i4)", err=30, iostat=status) 1, 2, 3
    error stop 3
30  jumps = jumps + 1
    if (status == 0) error stop 4

    write(lines, "(i4)", err=40) 11, 12
    if (lines(1) /= "  11" .or. lines(2) /= "  12") error stop 5
    if (jumps /= 3) error stop 6
    print *, "ok"
    stop
40  error stop 7
end program
