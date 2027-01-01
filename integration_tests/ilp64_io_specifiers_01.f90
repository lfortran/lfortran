program ilp64_io_specifiers_01
    implicit none
    integer :: u, ios, num, rcl
    logical :: is_open, exists
    character(len=32) :: line

    if (kind(u) /= 8) error stop 1
    u = 23

    open(unit=u, file="ilp64_io_specifiers_01.txt", status="replace", iostat=ios)
    if (ios /= 0) error stop 2

    write(u, '(A)') "hello"
    flush(unit=u, iostat=ios)
    if (ios /= 0) error stop 3

    backspace(unit=u, iostat=ios)
    if (ios /= 0) error stop 4

    rewind(unit=u, iostat=ios)
    if (ios /= 0) error stop 5

    inquire(unit=u, opened=is_open, exist=exists, number=num, recl=rcl, iostat=ios)
    if (ios /= 0) error stop 6
    if (.not. is_open) error stop 7
    if (.not. exists) error stop 8
    if (num /= u) error stop 9

    read(u, '(A)') line
    if (trim(line) /= "hello") error stop 10

    endfile(unit=u, iostat=ios)
    if (ios /= 0) error stop 11

    close(unit=u, status="delete", iostat=ios)
    if (ios /= 0) error stop 12

    print *, "ok"
end program
