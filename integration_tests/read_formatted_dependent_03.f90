! IOSTAT=, END=, ERR=, SIZE= and the file position after a formatted READ
! whose loop bound or subscript uses a value of the same statement.
program read_formatted_dependent_03
    implicit none
    integer :: u, n, i, k, ios, sz, a(4)
    character(20) :: s

    open(newunit=u, status='scratch')
    write(u, '(a)') ' 3 1 2 3 8'
    write(u, '(a)') ' 0 5'
    write(u, '(a)') ' x 1 2'
    write(u, '(a)') ' 3 1 2'
    rewind(u)

    a = 0
    read(u, '(5i2)', iostat=ios) n, (a(i), i=1,n)
    if (ios /= 0 .or. any(a /= [1, 2, 3, 0])) error stop 1
    ! The next record, even if a loop has no iterations
    read(u, '(5i2)', iostat=ios) n, (a(i), i=1,n)
    if (ios /= 0 .or. n /= 0) error stop 2
    ! No bound uses a value that could not be read
    a = 7
    n = 4
    read(u, '(5i2)', iostat=ios) n, (a(i), i=1,n)
    if (ios <= 0 .or. any(a /= 7)) error stop 3
    ! The last record is too short, but it is padded
    rewind(u)
    do i = 1, 3
        read(u, '(a)')
    end do
    read(u, '(5i2)', iostat=ios) n, (a(i), i=1,n)
    if (ios /= 0 .or. any(a /= [1, 2, 0, 7])) error stop 4
    ! End of file, at the first item
    n = 1
    a = 7
    read(u, '(5i2)', iostat=ios) n, (a(i), i=1,n)
    if (.not. is_iostat_end(ios) .or. any(a /= 7)) error stop 5
    ! End of file, after reversion in the loop
    rewind(u)
    do i = 1, 3
        read(u, '(a)')
    end do
    read(u, '(2i2)', end=10, err=20) n, (a(i), i=1,n)
    error stop 6
20  error stop 7
10  if (n /= 3 .or. a(1) /= 1) error stop 8

    rewind(u)
    do i = 1, 2
        read(u, '(a)')
    end do
    read(u, '(3i2)', end=30, err=40) n, (a(i), i=1,n)
    error stop 9
30  error stop 10

    ! ADVANCE='NO' stays in the record, and SIZE= counts all characters
40  rewind(u)
    a = 0
    read(u, '(4i2)', advance='no', size=sz, iostat=ios) n, (a(i), i=1,n)
    if (ios /= 0 .or. sz /= 8) error stop 11
    if (any(a /= [1, 2, 3, 0])) error stop 12
    read(u, '(i2)') k
    if (k /= 8) error stop 13
    ! End of record
    backspace(u)
    read(u, '(i2,2i5)', advance='no', size=sz, iostat=ios) n, (a(i), i=1,n-1)
    if (.not. is_iostat_eor(ios) .or. sz /= 10) error stop 14
    ! An error: SIZE= includes the field, and the next record follows
    rewind(u)
    write(u, '(a)') ' 2 1xx 5', ' x 2 3', ' 4 5'
    rewind(u)
    n = 0
    read(u, '(4i2)', advance='no', size=sz, iostat=ios) n, (a(i), i=1,n)
    if (ios <= 0 .or. sz /= 6 .or. n /= 2) error stop 18
    read(u, '(4i2)', advance='no', size=sz, iostat=ios) n, (a(i), i=1,n)
    if (ios <= 0 .or. sz /= 2) error stop 19
    read(u, '(2i2)') n, k
    if (n /= 4 .or. k /= 5) error stop 20
    close(u)

    ! Internal unit
    s = ' 2 1 2'
    a = 0
    read(s, '(2i2)', iostat=ios) n, (a(i), i=1,n)
    if (.not. is_iostat_end(ios) .or. a(1) /= 1) error stop 15
    s = ' 2 1 y'
    read(s, '(3i2)', err=50) n, (a(i), i=1,n)
    error stop 16
50  if (n /= 2) error stop 17
    print *, "ok"
end program
