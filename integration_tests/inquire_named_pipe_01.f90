program inquire_named_pipe_01
    ! INQUIRE and OPEN must not wait for the other end of a named pipe, and
    ! INQUIRE finds a file that may not be read
    use, intrinsic :: iso_c_binding, only: c_int
    implicit none

    interface
        integer(c_int) function make_files() bind(c)
            import :: c_int
        end function
        subroutine remove_files() bind(c)
        end subroutine
    end interface

    character(*), parameter :: pipe = "inquire_named_pipe_01.fifo"
    character(*), parameter :: secret = "inquire_named_pipe_01.dat"
    logical :: found
    integer :: writer, reader, i, length, value
    character(5) :: word

    select case (make_files())
    case (0)
    case (1)
        print *, "no named pipes on this system"
        stop
    case default
        error stop 1
    end select

    inquire(file=secret, exist=found, size=length)
    if (.not. found) error stop 2
    if (length /= 7) error stop 3

    found = .false.
    inquire(file=pipe, exist=found)
    if (.not. found) error stop 4

    ! Without ACTION=, the pipe is opened for reading and writing
    open(newunit=writer, file=pipe, form="formatted", status="old", position="asis")
    open(newunit=reader, file=pipe, form="formatted", status="old", action="read")
    do i = 1, 3
        write(writer, *) "again"
        write(writer, "(a,i4)") "count", 10*i
        flush(writer)
        read(reader, *) word
        if (word /= "again") error stop 5
        read(reader, "(a5,i4)") word, value
        if (word /= "count" .or. value /= 10*i) error stop 6
    end do
    close(reader)
    close(writer)

    call remove_files()
    inquire(file=pipe, exist=found)
    if (found) error stop 7
    inquire(file=secret, exist=found)
    if (found) error stop 8
end program
