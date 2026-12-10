program write_internal_iostat_02
    implicit none
    character(len=32) :: buf
    character(len=16) :: fmt
    integer :: ios

    ! Unrecognized character in format string (pFlogger test_badFormat)
    fmt = '(i2.2-)'
    ios = 0
    write(buf, fmt, iostat=ios) 1
    if (ios <= 0) error stop 1

    ! Missing comma between descriptors
    fmt = '(i2 i2)'
    ios = 0
    write(buf, fmt, iostat=ios) 1, 2
    if (ios <= 0) error stop 2

    ! Unbalanced outer parenthesis
    fmt = '(i2'
    ios = 0
    write(buf, fmt, iostat=ios) 1
    if (ios <= 0) error stop 3

    ! Unbalanced inner parenthesis
    fmt = '((i2)'
    ios = 0
    write(buf, fmt, iostat=ios) 1
    if (ios <= 0) error stop 4

    ! Invalid specifier after S
    fmt = '(s9)'
    ios = 0
    write(buf, fmt, iostat=ios) 1
    if (ios <= 0) error stop 5

    ! Invalid rounding mode after R
    fmt = '(r9)'
    ios = 0
    write(buf, fmt, iostat=ios) 1
    if (ios <= 0) error stop 6

    ! Missing positive width for T descriptor
    fmt = '(t)'
    ios = 0
    write(buf, fmt, iostat=ios) 1
    if (ios <= 0) error stop 7

    ! Missing outer parentheses
    fmt = 'i2'
    ios = 0
    write(buf, fmt, iostat=ios) 1
    if (ios <= 0) error stop 8

    ! Valid format still succeeds afterwards
    fmt = '(i2.2)'
    ios = 99
    write(buf, fmt, iostat=ios) 1
    if (ios /= 0 .or. trim(buf) /= '01') error stop 9

    print *, "ok"
end program write_internal_iostat_02
