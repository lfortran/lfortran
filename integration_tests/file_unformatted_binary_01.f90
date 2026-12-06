program file_unformatted_binary_01
    ! Unformatted files hold bytes, not text: a line feed is not written as a
    ! carriage return and a line feed, a carriage return before a line feed
    ! is kept on input, and a 0x1A byte does not end the file.
    implicit none
    character(len=*), parameter :: name = "file_unformatted_binary_01.bin"
    character(len=8), parameter :: bytes = achar(10) // achar(13) // &
        achar(10) // achar(26) // "A" // achar(26) // achar(13) // "B"
    character(len=8) :: got
    character(len=1) :: tail
    integer :: unit, ios
    integer(8) :: size

    ! Stream access
    open(newunit=unit, file=name, access='stream', form='unformatted', &
        status='replace', action='write')
    write(unit) bytes, bytes
    close(unit)
    inquire(file=name, size=size)
    if (size /= 16) error stop "stream: file size"
    open(newunit=unit, file=name, access='stream', form='unformatted', &
        status='old', action='read')
    read(unit, iostat=ios) got
    if (ios /= 0) error stop "stream: first read"
    if (got /= bytes) error stop "stream: first value"
    read(unit, pos=12, iostat=ios) got(1:5)
    if (ios /= 0) error stop "stream: read after 0x1A"
    if (got(1:5) /= bytes(4:8)) error stop "stream: value after 0x1A"
    read(unit, iostat=ios) tail
    if (ios >= 0) error stop "stream: end of file"
    close(unit, status='delete')

    ! Sequential access: the record markers are binary too
    open(newunit=unit, file=name, form='unformatted', status='replace', &
        action='write')
    write(unit) bytes
    write(unit) bytes
    close(unit)
    inquire(file=name, size=size)
    if (size /= 2*(8 + 8)) error stop "sequential: file size"
    open(newunit=unit, file=name, form='unformatted', status='old', &
        action='read')
    read(unit, iostat=ios) got
    if (ios /= 0 .or. got /= bytes) error stop "sequential: first record"
    read(unit, iostat=ios) got
    if (ios /= 0 .or. got /= bytes) error stop "sequential: second record"
    close(unit, status='delete')
    print *, "ok"
end program
