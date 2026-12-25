program formatted_read_pipe_01
    ! T and TL in formatted READ from a pipe, which cannot seek back
    use iso_c_binding, only: c_int, c_size_t, c_char
    implicit none
    interface
        integer(c_int) function c_pipe(fds) bind(c, name="pipe")
            import :: c_int
            integer(c_int), intent(out) :: fds(2)
        end function
        integer(c_size_t) function c_write(fd, buf, count) bind(c, name="write")
            import :: c_int, c_char, c_size_t
            integer(c_int), value :: fd
            character(kind=c_char), intent(in) :: buf(*)
            integer(c_size_t), value :: count
        end function
        integer(c_int) function c_dup2(from, to) bind(c, name="dup2")
            import :: c_int
            integer(c_int), value :: from, to
        end function
        integer(c_int) function c_close(fd) bind(c, name="close")
            import :: c_int
            integer(c_int), value :: fd
        end function
    end interface
    character(len=*), parameter :: nl = new_line("a")
    character(len=*), parameter :: text = &
        " 12345  6.5" // nl // &
        "abcdef" // nl // &
        "0123456789" // nl // &
        "short" // nl // &
        "first" // nl // &
        "second" // nl // &
        "PQRSTUV" // nl // &
        "xy" // nl // &
        "tabbed" // nl // &
        "last" // nl // &
        "r4ghi"
    integer(c_int) :: fds(2)
    integer :: i(4), j, ios
    real :: x
    character(len=3) :: a, b, c
    character(len=6) :: s, t

    if (c_pipe(fds) /= 0) error stop "pipe"
    if (c_write(fds(2), text, len(text, kind=c_size_t)) /= len(text)) error stop "write"
    if (c_dup2(fds(1), 0_c_int) /= 0) error stop "dup2"
    if (c_close(fds(2)) /= 0) error stop "close"

    ! Back to the first column and by a number of columns, then forward
    read(5, "(i6,t1,i6,tl6,i4,tl9,i3,t9,f4.1)") i, x
    if (any(i /= [12345, 12345, 123, 12])) error stop 1
    if (x /= 6.5) error stop 2

    ! Back after the end of a record that is shorter than the format
    read(5, "(a3,a6,t2,a3,tl100,a3)") a, s, b, c
    if (a /= "abc" .or. s /= "def" .or. b /= "bcd" .or. c /= "abc") error stop 3

    ! T to a later column, with a field that ends after the record, and back
    read(*, "(t9,a3,t1,i2)") a, j
    if (a /= "89" .or. j /= 1) error stop 4
    read(*, "(t20,a3)") a
    if (a /= "") error stop 10

    ! T counts from the start of each record
    read(5, "(a6,t2,a3/t3,a3,t1,a6)") s, a, b, t
    if (s /= "first" .or. a /= "irs" .or. b /= "con" .or. t /= "second") error stop 5

    ! The next statement reads what the tabs left unread
    read(5, "(t6,tl4,a2)", advance="no") a
    read(5, "(a3)", advance="no") b
    read(5, "(a2,tl2,a3)") c, s
    if (a /= "QR" .or. b /= "STU" .or. c /= "V" .or. s /= "V") error stop 6

    read(5, "(a2,t1,a2)") a, b
    if (a /= "xy" .or. b /= "xy") error stop 7
    ! TL after the last item
    read(5, "(a3,tl2)", advance="no") a
    read(5, "(a3)") b
    if (a /= "tab" .or. b /= "abb") error stop 11
    read(5, "(a6,t4,a3)") s, a
    if (s /= "last" .or. a /= "t") error stop 8
    ! A slash after the last item, in a last record without a newline
    read(5, "(a5,/)", advance="no", iostat=ios) s
    if (ios /= 0 .or. s /= "r4ghi") error stop 12
    read(5, "(a3,t1,a3)", iostat=ios) a, b
    if (ios >= 0) error stop 9
end program
