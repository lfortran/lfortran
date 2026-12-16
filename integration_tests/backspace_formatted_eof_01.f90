program backspace_formatted_eof_01
    ! BACKSPACE after end-of-file on a formatted sequential file steps back
    ! over only the endfile record, not the last data record.
    implicit none
    integer :: u, ios, k, vals(4), n
    character(len=20) :: line
    character(len=1) :: c1

    ! 1. List-directed READ to EOF, BACKSPACE, WRITE appends after last record
    open(newunit=u, file='backspace_formatted_eof_01.dat', form='formatted', status='replace')
    write(u, *) 1
    write(u, *) 2
    write(u, *) 3
    close(u)

    open(newunit=u, file='backspace_formatted_eof_01.dat', form='formatted', status='old')
    do
        read(u, *, iostat=ios) k
        if (ios /= 0) exit
    end do
    if (ios >= 0) error stop 1
    backspace(u)
    write(u, *) 4
    rewind(u)
    n = 0
    do
        read(u, *, iostat=ios) k
        if (ios /= 0) exit
        n = n + 1
        vals(n) = k
    end do
    if (n /= 4) error stop 2
    if (vals(1) /= 1 .or. vals(2) /= 2 .or. vals(3) /= 3 .or. vals(4) /= 4) error stop 3
    close(u, status='delete')

    ! 2. ENDFILE, BACKSPACE, WRITE appends after last record
    open(newunit=u, file='backspace_formatted_eof_01.dat', form='formatted', status='replace')
    write(u, *) 10
    write(u, *) 20
    write(u, *) 30
    endfile(u)
    backspace(u)
    write(u, *) 40
    rewind(u)
    n = 0
    do
        read(u, *, iostat=ios) k
        if (ios /= 0) exit
        n = n + 1
        vals(n) = k
    end do
    if (n /= 4) error stop 4
    if (vals(1) /= 10 .or. vals(2) /= 20 .or. vals(3) /= 30 .or. vals(4) /= 40) error stop 5
    close(u, status='delete')

    ! 3. Formatted READ to EOF, 1st BACKSPACE stays at EOF, 2nd BACKSPACE re-reads last record
    open(newunit=u, file='backspace_formatted_eof_01.dat', form='formatted', status='replace')
    write(u, '(a)') 'first'
    write(u, '(a)') 'second'
    close(u)

    open(newunit=u, file='backspace_formatted_eof_01.dat', form='formatted', status='old', action='read')
    read(u, '(a)', iostat=ios) line
    if (ios /= 0 .or. trim(line) /= 'first') error stop 6
    read(u, '(a)', iostat=ios) line
    if (ios /= 0 .or. trim(line) /= 'second') error stop 7
    read(u, '(a)', iostat=ios) line
    if (ios >= 0) error stop 8

    ! First BACKSPACE moves before endfile record; next READ still hits EOF
    backspace(u)
    read(u, '(a1)', iostat=ios) c1
    if (ios >= 0) error stop 9

    ! Two BACKSPACEs after EOF move before the last data record
    backspace(u)
    backspace(u)
    read(u, '(a)', iostat=ios) line
    if (ios /= 0 .or. trim(line) /= 'second') error stop 10

    ! Empty-iolist list-directed READ to EOF
    read(u, *, iostat=ios)
    if (ios >= 0) error stop 11
    backspace(u)
    read(u, '(a1)', iostat=ios) c1
    if (ios >= 0) error stop 12

    ! REWIND clears after-endfile state cleanly
    rewind(u)
    read(u, '(a)', iostat=ios) line
    if (ios /= 0 .or. trim(line) /= 'first') error stop 13
    close(u, status='delete')

    ! 4. Empty file: READ hits EOF, BACKSPACE stays at start
    open(newunit=u, file='backspace_formatted_eof_01.dat', form='formatted', status='replace')
    close(u)
    open(newunit=u, file='backspace_formatted_eof_01.dat', form='formatted', status='old', action='read')
    read(u, '(a)', iostat=ios) line
    if (ios >= 0) error stop 14
    backspace(u)
    backspace(u)
    read(u, '(a)', iostat=ios) line
    if (ios >= 0) error stop 15
    close(u, status='delete')

    print *, "PASS"
end program backspace_formatted_eof_01
