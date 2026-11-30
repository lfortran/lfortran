program file_78
    ! ACCESS='APPEND' is a nonstandard extension: sequential access,
    ! positioned at end of file (issue #19453).
    implicit none
    integer :: u
    character(len=32) :: line
    character(len=8) :: acc
    integer :: ios

    call check('file_78_a.txt')
    open(newunit=u, file='file_78_b.txt', status='replace')
    write(u, '(a)') 'first'
    close(u)
    open(newunit=u, file='file_78_b.txt', status='old', access='APPEND', &
        position='append')
    write(u, '(a)') 'second'
    close(u)
    open(newunit=u, file='file_78_b.txt', status='old', action='read')
    read(u, '(a)', iostat=ios) line
    if (ios /= 0) error stop 5
    if (trim(line) /= 'first') error stop 6
    read(u, '(a)', iostat=ios) line
    if (ios /= 0) error stop 7
    if (trim(line) /= 'second') error stop 8
    close(u, status='delete')

    acc = 'append'
    open(newunit=u, file='file_78_c.txt', status='replace')
    write(u, '(a)') 'first'
    close(u)
    open(newunit=u, file='file_78_c.txt', status='old', access=acc)
    write(u, '(a)') 'second'
    close(u)
    open(newunit=u, file='file_78_c.txt', status='old', action='read')
    read(u, '(a)', iostat=ios) line
    if (ios /= 0) error stop 9
    if (trim(line) /= 'first') error stop 10
    read(u, '(a)', iostat=ios) line
    if (ios /= 0) error stop 11
    if (trim(line) /= 'second') error stop 12
    close(u, status='delete')
contains
    subroutine check(filename)
        character(len=*), intent(in) :: filename
        integer :: u
        character(len=32) :: line
        integer :: ios
        open(newunit=u, file=filename, status='replace')
        write(u, '(a)') 'first'
        close(u)
        open(newunit=u, file=filename, status='old', access='append')
        write(u, '(a)') 'second'
        close(u)
        open(newunit=u, file=filename, status='old', action='read')
        read(u, '(a)', iostat=ios) line
        if (ios /= 0) error stop 1
        if (trim(line) /= 'first') error stop 2
        read(u, '(a)', iostat=ios) line
        if (ios /= 0) error stop 3
        if (trim(line) /= 'second') error stop 4
        close(u, status='delete')
    end subroutine check
end program file_78
