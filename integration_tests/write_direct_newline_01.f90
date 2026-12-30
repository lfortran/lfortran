! A newline character in the data of a formatted direct access WRITE is a
! character of the record. Only the format (a slash or format reversion) ends
! a record.
program write_direct_newline_01
    implicit none
    character(1), parameter :: nl = new_line('a')
    character(6) :: lines(2)
    character(48) :: bytes
    integer :: u, n

    open(newunit=u, file='write_direct_newline_01.dat', access='direct', &
        form='formatted', recl=6, status='replace')
    ! A newline at the end, in the middle and at the start of a record
    write(u, '(a5,a1)', rec=1) 'abc  ', nl
    write(u, '(a)', rec=2) 'd' // nl // 'e'
    write(u, '(a1,i5)', rec=3) nl, 42
    ! With a slash in the format
    write(u, '(a5,a1/a5,a1)', rec=4) 'fg   ', nl, 'h    ', nl
    ! With format reversion
    lines = ['ij' // repeat(' ', 3) // nl, 'k' // repeat(' ', 4) // nl]
    write(u, '(a)', rec=6) lines
    ! With a format chosen at run time
    write(u, '(' // 'a,a' // ')', rec=8) 'l', nl
    close(u)

    open(newunit=u, file='write_direct_newline_01.dat', access='stream', &
        form='unformatted', status='old')
    inquire(u, size=n)
    if (n /= 48) error stop 1
    read(u) bytes
    close(u, status='delete')
    if (bytes(1:6) /= 'abc  ' // nl) error stop 2
    if (bytes(7:12) /= 'd' // nl // 'e   ') error stop 3
    if (bytes(13:18) /= nl // '   42') error stop 4
    if (bytes(19:24) /= 'fg   ' // nl) error stop 5
    if (bytes(25:30) /= 'h    ' // nl) error stop 6
    if (bytes(31:36) /= lines(1)) error stop 7
    if (bytes(37:42) /= lines(2)) error stop 8
    if (bytes(43:48) /= 'l' // nl // '    ') error stop 9
end program
