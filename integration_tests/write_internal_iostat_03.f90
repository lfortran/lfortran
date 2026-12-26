program write_internal_iostat_03
    ! A scalar internal file has one record: a WRITE that needs a second
    ! record gives the end-of-file condition
    use iso_fortran_env, only: iostat_end
    implicit none

    character(len=20) :: s, t(3)
    character(len=:), allocatable :: d
    character(len=8) :: fmt
    integer :: ios

    ! Format reversion
    ios = 99
    write(s, '(f8.3)', iostat=ios) [1.0, 2.0]
    if (ios /= iostat_end) error stop 1

    ! Format known only at run time
    fmt = '(i4)'
    ios = 99
    write(s, fmt, iostat=ios) 1, 2, 3
    if (ios /= iostat_end) error stop 2

    ! Slash edit descriptor, also without data after it
    ios = 99
    write(s, '(a,/,a)', iostat=ios) 'one', 'two'
    if (ios /= iostat_end) error stop 3
    ios = 99
    write(s, '(a/)', iostat=ios) 'one'
    if (ios /= iostat_end) error stop 4

    ! Substring, array element and allocated deferred-length variable
    ios = 99
    write(s(3:12), '(i2)', iostat=ios) 1, 2
    if (ios /= iostat_end) error stop 5
    ios = 99
    write(t(2), '(i2)', iostat=ios) 1, 2
    if (ios /= iostat_end) error stop 6
    allocate(character(len=15) :: d)
    ios = 99
    write(d, '(i2)', iostat=ios) 1, 2
    if (ios /= iostat_end) error stop 7
    if (len(d) /= 15) error stop 8

    ! One record is enough
    ios = 99
    write(s, '(2i4)', iostat=ios) 1, 2
    if (ios /= 0) error stop 9
    if (s /= '   1   2') error stop 10
    ios = 99
    write(s, '(i4,:,/)', iostat=ios) 7
    if (ios /= 0) error stop 11
    if (s /= '   7') error stop 12

    ! A newline character in the data does not end the record
    ios = 99
    write(s, '(a,i2)', iostat=ios) 'a' // new_line('a') // 'b', 5
    if (ios /= 0) error stop 13
    if (s /= 'a' // new_line('a') // 'b 5') error stop 14

    ! An array has one record per element
    ios = 99
    write(t, '(f8.3)', iostat=ios) [1.0, 2.0, 3.0]
    if (ios /= 0) error stop 15
    if (t(1) /= '   1.000' .or. t(3) /= '   3.000') error stop 16

    print *, 'ok'
end program write_internal_iostat_03
