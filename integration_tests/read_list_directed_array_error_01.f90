! A list-directed READ from an internal file into an array reports an error
! for a malformed value, the end of the file only when no value is left, and
! neither for null values.
program read_list_directed_array_error_01
    implicit none
    character(32) :: bad, short, null
    integer :: i4(3), ios
    integer(8) :: i8(3)
    real(4) :: r4(3)
    real(8) :: r8(3), r8_2d(2, 2)
    logical :: l(3)
    complex(4) :: c4(3)
    complex(8) :: c8(3)

    bad = 'x9 zz'
    read(bad, *, iostat=ios) i4
    if (ios <= 0) error stop 1
    read(bad, *, iostat=ios) i8
    if (ios <= 0) error stop 2
    read(bad, *, iostat=ios) r4
    if (ios <= 0) error stop 3
    read(bad, *, iostat=ios) r8
    if (ios <= 0) error stop 4
    read(bad, *, iostat=ios) l
    if (ios <= 0) error stop 5
    read(bad, *, iostat=ios) c4
    if (ios <= 0) error stop 6
    read(bad, *, iostat=ios) c8
    if (ios <= 0) error stop 7

    ! ERR= rather than END=
    read(bad, *, err=10, end=20) r8
    error stop 8
20  error stop 9
10  continue

    ! The malformed value is the last one
    bad = '1.5 2.5 3.5x'
    r4 = 7
    r8 = 7
    read(bad, *, iostat=ios) r4
    if (ios <= 0) error stop 10
    if (any(r4 /= [1.5, 2.5, 7.0])) error stop 11
    read(bad, *, iostat=ios) r8(1:3:1)
    if (ios <= 0) error stop 12
    if (any(r8 /= [1.5d0, 2.5d0, 7d0])) error stop 13
    r8 = 7
    read(bad, *, iostat=ios) r8(3:1:-1)
    if (ios <= 0) error stop 14
    if (any(r8 /= [7d0, 2.5d0, 1.5d0])) error stop 15
    r8_2d = 7
    read(bad, *, iostat=ios) r8_2d
    if (ios <= 0) error stop 16
    if (r8_2d(1, 1) /= 1.5d0 .or. r8_2d(2, 1) /= 2.5d0) error stop 17
    if (any(r8_2d(:, 2) /= 7)) error stop 18

    ! Too few values
    short = '1.5 2.5'
    read(short, *, iostat=ios) r4
    if (.not. is_iostat_end(ios)) error stop 19
    read(short, *, iostat=ios) r8
    if (.not. is_iostat_end(ios)) error stop 20
    short = 'T F,'
    read(short, *, iostat=ios) l
    if (.not. is_iostat_end(ios)) error stop 21
    short = '(1,2)'
    read(short, *, iostat=ios) c4
    if (.not. is_iostat_end(ios)) error stop 22
    read(short, *, iostat=ios) c8
    if (.not. is_iostat_end(ios)) error stop 23

    ! Null values
    null = '1,,3'
    i4 = 7
    i8 = 7
    r4 = 7
    r8 = 7
    read(null, *) i4
    if (any(i4 /= [1, 7, 3])) error stop 24
    read(null, *) i8
    if (any(i8 /= [1, 7, 3])) error stop 25
    read(null, *) r4
    if (any(r4 /= [1, 7, 3])) error stop 26
    read(null, *) r8
    if (any(r8 /= [1, 7, 3])) error stop 27
    null = 'F, , F'
    l = .true.
    read(null, *) l
    if (l(1) .or. .not. l(2) .or. l(3)) error stop 28
    null = '(1,2),,(3,4)'
    c4 = 7
    c8 = 7
    read(null, *) c4
    if (any(c4 /= [(1, 2), (7, 0), (3, 4)])) error stop 29
    read(null, *) c8
    if (any(c8 /= [(1, 2), (7, 0), (3, 4)])) error stop 30
    null = ',,,'
    read(null, *) r4
    if (any(r4 /= [1, 7, 3])) error stop 31

    print *, "ok"
end program
