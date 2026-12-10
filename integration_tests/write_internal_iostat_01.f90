program write_internal_iostat_01
    use iso_fortran_env, only: iostat_end, iostat_eor
    implicit none

    character(len=0) :: s0
    character(len=1) :: s1, b1(1)
    character(len=2) :: s2
    character(len=3) :: s3
    character(len=16) :: s16
    character(len=12) :: r(10)
    character(len=9) :: recs(2)
    integer :: i, ios, eor, eof

    ! Scalar internal file: zero-length and too-short record -> IOSTAT_EOR (-2)
    ios = 99
    write(s0, '(i0)', iostat=ios) 1
    if (ios /= iostat_eor) error stop 1

    ios = 99
    write(s0, '(a)', iostat=ios) ''
    if (ios /= 0) error stop 2

    ios = 99
    write(s1, '(i0)', iostat=ios) 1
    if (ios /= 0 .or. s1 /= '1') error stop 3

    ios = 99
    write(s1, '(i0)', iostat=ios) 12
    if (ios /= iostat_eor) error stop 4

    ios = 99
    write(s2, '(i0)', iostat=ios) 123
    if (ios /= iostat_eor) error stop 5

    ios = 99
    write(s3, '(i5)', iostat=ios) 42
    if (ios /= iostat_eor) error stop 6

    ios = 99
    write(s2, '(a)', iostat=ios) 'abcdef'
    if (ios /= iostat_eor) error stop 7

    ios = 99
    write(s16, '(a)', iostat=ios) 'test_logAboveThreshold'
    if (ios /= iostat_eor) error stop 8

    ! Character array internal file: pFlogger DynamicBuffer probe pattern
    eor = 0
    eof = 0
    write(b1, '(i2)', iostat=eor) 1
    write(b1, '(i1/)', iostat=eof) 1
    if (eor /= iostat_eor) error stop 9
    if (eof /= iostat_end) error stop 10

    ! Character array internal file: exceeding number of records -> IOSTAT_END (-1)
    r = '0123456789AB'
    ios = 99
    write(r, '(i12)', iostat=ios) (i, i = 1, 11)
    if (ios /= iostat_end) error stop 11

    ! Character array internal file: overlong record -> IOSTAT_EOR (-2)
    ios = 99
    write(r, '(i13)', iostat=ios) 1
    if (ios /= iostat_eor) error stop 12

    ! Character array internal file: fitting multi-record write -> 0
    recs = '#'
    ios = 99
    write(recs, '(3i3/3i3)', iostat=ios) 1, 2, 3, 4, 5, 6
    if (ios /= 0) error stop 13
    if (recs(1) /= '  1  2  3' .or. recs(2) /= '  4  5  6') error stop 14

    ! Character array internal file: fitting implied-do -> 0, untouched tail preserved
    r = 'XXXXXXXXXXXX'
    ios = 99
    write(r, '(i12)', iostat=ios) (i, i = 1, 3)
    if (ios /= 0) error stop 15
    if (r(1) /= '           1' .or. r(3) /= '           3') error stop 16
    if (r(4) /= 'XXXXXXXXXXXX') error stop 17

    print *, "ok"
end program write_internal_iostat_01
