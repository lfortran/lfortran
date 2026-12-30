program formatted_read_12
! X and TR may move the position past the end of the record "if no characters
! are transmitted from such positions" (F2018 13.8.1.1), so this alone is no
! end of record, and the next READ continues in the same record.
! GFortran signals an end of record here, so this test has no gfortran label.
! The same records are read from a file, from redirected standard input (the
! program runs itself as a child) and from a pipe.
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
character(*), parameter :: nl = new_line("a")
character(*), parameter :: text = repeat("r1abc" // nl, 9) // &
    "r2def" // nl // "r2def"
character(*), parameter :: name = "formatted_read_12_in.txt"
character(1024) :: executable
integer(c_int) :: fds(2)
integer :: u, ios

if (command_argument_count() > 0) then
    call check(5)
    stop
end if

open(newunit=u, file=name, status="replace", access="stream", form="unformatted")
write(u) text
close(u)
open(newunit=u, file=name, status="old")
call check(u)

call get_command_argument(0, executable)
call execute_command_line('"' // trim(executable) // '" child < ' // name, exitstat=ios)
if (ios /= 0) error stop 1
close(u, status="delete")

if (c_pipe(fds) /= 0) error stop 2
if (c_write(fds(2), text, len(text, kind=c_size_t)) /= len(text)) error stop 3
if (c_dup2(fds(1), 0_c_int) /= 0) error stop 4
if (c_close(fds(2)) /= 0) error stop 5
call check(5)
call check_string()

contains

    ! A slash in a character string of the format does not end the record.
    ! Such a string is not standard in input; GFortran signals an error.
    subroutine check_string()
    character(20) :: fmt(3)
    character(2) :: a
    integer :: i, v
    fmt(1) = '(a2," a/b")'
    fmt(2) = "(a2,1x,'//')"
    fmt(3) = '(2(a2,"/"))'
    open(newunit=v, status="scratch", form="formatted")
    write(v, '(a)') "r1", "r2", "r3", "r4"
    do i = 1, size(fmt)
        rewind(v)
        read(v, fmt(i)) a
        if (a /= "r1") error stop 21
        read(v, '(a2)') a
        if (a /= "r2") error stop 22
    end do
    close(v)
    end subroutine

    subroutine check(unit)
    integer, intent(in) :: unit
    character(5) :: a
    character(1) :: b
    integer :: i, ios

    read(unit, '(a5,1x)', advance="no", iostat=ios) a
    if (ios /= 0 .or. a /= "r1abc") error stop 10
    call expect_rest(unit, "")
    read(unit, '(a3,9x)', advance="no", iostat=ios) a
    if (ios /= 0 .or. a /= "r1a") error stop 11
    call expect_rest(unit, "")
    read(unit, '(a3,tr9)', advance="no", iostat=ios) a
    if (ios /= 0 .or. a /= "r1a") error stop 12
    call expect_rest(unit, "")

    ! No IOSTAT= is needed
    read(unit, '(a3,3x)', advance="no") a
    call expect_rest(unit, "")
    read(unit, '(9x)', advance="no")
    call expect_rest(unit, "")

    ! Back into the record
    read(unit, '(a3,9x,tl9)', advance="no", iostat=ios) a
    if (ios /= 0) error stop 13
    call expect_rest(unit, "bc")
    read(unit, '(a3,2(tr4),1x,tl8,a1)', advance="no", iostat=ios) a, b
    if (ios /= 0 .or. b /= "c") error stop 14
    call expect_rest(unit, "")

    ! The slash ends the record
    read(unit, '(a3,9x,/,a1)', advance="no", iostat=ios) a, b
    if (ios /= 0 .or. b /= "r") error stop 15
    call expect_rest(unit, "1abc")

    ! End of record once a character is read there
    read(unit, '(a3,9x,a1)', advance="no", iostat=ios) a, b
    if (.not. is_iostat_eor(ios)) error stop 16

    ! The last record has no newline
    read(unit, '(a3,9x,tl9,a1)', advance="no", iostat=ios) a, b
    if (ios /= 0 .or. a /= "r2d" .or. b /= "e") error stop 17
    read(unit, '(9x,tl9)', advance="no", iostat=ios)
    if (ios /= 0) error stop 18
    call expect_rest(unit, "f")
    end subroutine

    subroutine expect_rest(unit, rest)
    integer, intent(in) :: unit
    character(*), intent(in) :: rest
    character(5) :: a
    integer :: ios
    a = "?"
    read(unit, '(a)', iostat=ios) a
    if (ios /= 0 .or. a /= rest) error stop 20
    end subroutine

end program
