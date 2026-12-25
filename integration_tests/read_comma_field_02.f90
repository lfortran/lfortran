program read_comma_field_02
! A comma ends a field in a formatted READ from a pipe, whose last record has
! no newline. X reaches the end of that record before the field is read.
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
character(*), parameter :: text = "4,56,7" // new_line("a") // "38,"
integer(c_int) :: fds(2)
integer :: i, j, k, ios

if (c_pipe(fds) /= 0) error stop "pipe"
if (c_write(fds(2), text, len(text, kind=c_size_t)) /= len(text)) error stop "write"
if (c_dup2(fds(1), 0_c_int) /= 0) error stop "dup2"
if (c_close(fds(2)) /= 0) error stop "close"

read(5, "(3i5)") i, j, k
if (i /= 4 .or. j /= 56 .or. k /= 7) error stop 1
! The comma ends the field, not the end of the file that X reached
read(5, "(5x,tl5,i5)", advance="no", iostat=ios) i
if (ios /= 0 .or. i /= 38) error stop 2
print *, "ok"
end program
