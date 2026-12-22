! A list-directed READ of character items from an internal file signals the
! end of the file when no value is left, and leaves the item unchanged.
program read_list_directed_string_end_01
    implicit none
    type :: t
        character(4) :: a
        character(4) :: b(2)
    end type
    character(1500) :: blank
    character(8) :: rec, recs(3)
    character(4) :: c1, c2, c(3), d(2, 2)
    character(4), allocatable :: e(:)
    type(t) :: s
    integer :: ios, i, j
    integer(8) :: ios8
    character(40) :: msg

    blank = ''

    ! Scalars
    c1 = 'old'
    read(blank, *, iostat=ios) c1
    if (.not. is_iostat_end(ios)) error stop 1
    if (c1 /= 'old') error stop 2
    read(blank(1:0), *, iostat=ios8) c1
    if (ios8 >= 0) error stop 3
    if (c1 /= 'old') error stop 4
    read(blank, *, err=10, end=20) c1
    error stop 5
10  error stop 6
20  continue
    rec = 'a'
    c2 = 'old'
    read(rec, *, iostat=ios) c1, c2
    if (.not. is_iostat_end(ios)) error stop 7
    if (c1 /= 'a' .or. c2 /= 'old') error stop 8

    ! A separator after the last value does not specify a null value
    rec = 'b,'
    read(rec, *, iostat=ios) c1, c2
    if (.not. is_iostat_end(ios)) error stop 9
    if (c1 /= 'b' .or. c2 /= 'old') error stop 10

    ! Whole arrays and array sections
    c = 'old'
    read(blank, *, iostat=ios) c
    if (.not. is_iostat_end(ios)) error stop 11
    if (any(c /= 'old')) error stop 12
    rec = 'a b'
    read(rec, *, iostat=ios) c
    if (.not. is_iostat_end(ios)) error stop 13
    if (c(1) /= 'a' .or. c(2) /= 'b' .or. c(3) /= 'old') error stop 14
    allocate(e(4))
    e = 'old'
    read(rec, *, iostat=ios) e(1:4:2), e(2)
    if (.not. is_iostat_end(ios)) error stop 15
    if (e(1) /= 'a' .or. e(2) /= 'old' .or. e(3) /= 'b') error stop 16
    d = 'old'
    read(rec, *, end=30) d
    error stop 17
30  if (d(1, 1) /= 'a' .or. d(2, 1) /= 'b' .or. any(d(:, 2) /= 'old')) error stop 18

    ! Implied do loops
    c = 'old'
    read(rec, *, iostat=ios) (c(i), i = 1, 3)
    if (.not. is_iostat_end(ios)) error stop 19
    if (c(1) /= 'a' .or. c(2) /= 'b' .or. c(3) /= 'old') error stop 20
    d = 'old'
    read(rec, *, iostat=ios) ((d(i, j), i = 1, 2), j = 1, 2)
    if (.not. is_iostat_end(ios)) error stop 21
    if (d(1, 1) /= 'a' .or. d(2, 1) /= 'b' .or. any(d(:, 2) /= 'old')) error stop 22

    ! Components
    s%a = 'old'
    s%b = 'old'
    read(blank, *, iostat=ios) s%a
    if (.not. is_iostat_end(ios)) error stop 23
    if (s%a /= 'old') error stop 24
    read(rec, *, iostat=ios) s%a, s%b
    if (.not. is_iostat_end(ios)) error stop 25
    if (s%a /= 'a' .or. s%b(1) /= 'b' .or. s%b(2) /= 'old') error stop 26

    ! A character array as the internal file
    recs = ''
    c1 = 'old'
    read(recs, *, iostat=ios) c1
    if (.not. is_iostat_end(ios)) error stop 27
    if (c1 /= 'old') error stop 28
    recs(1) = 'a'
    recs(3) = 'b'
    c = 'old'
    read(recs, *, iostat=ios) c
    if (.not. is_iostat_end(ios)) error stop 29
    if (c(1) /= 'a' .or. c(2) /= 'b' .or. c(3) /= 'old') error stop 30
    read(recs, *, iostat=ios) c1, c2
    if (ios /= 0) error stop 31
    if (c1 /= 'a' .or. c2 /= 'b') error stop 32

    ! An empty constant, null values and a slash are not the end of the file
    rec = "''"
    read(rec, *, iostat=ios) c1
    if (ios /= 0) error stop 33
    if (c1 /= '') error stop 34
    c = 'old'
    rec = 'a,,b'
    read(rec, *, iostat=ios) c
    if (ios /= 0) error stop 35
    if (c(1) /= 'a' .or. c(2) /= 'old' .or. c(3) /= 'b') error stop 36
    c = 'old'
    read(rec, *, iostat=ios) c(1), c(2), c(3)
    if (ios /= 0) error stop 37
    if (c(1) /= 'a' .or. c(2) /= 'old' .or. c(3) /= 'b') error stop 38
    c = 'old'
    rec = ',,'
    read(rec, *, iostat=ios) c(1:2)
    if (ios /= 0) error stop 39
    read(rec, *, iostat=ios) c(1), c(2)
    if (ios /= 0) error stop 40
    rec = '3*'
    read(rec, *, iostat=ios) c
    if (ios /= 0) error stop 41
    rec = '/'
    read(rec, *, iostat=ios) c, c1
    if (ios /= 0) error stop 42
    if (any(c /= 'old')) error stop 43

    ! IOMSG= is set at the end of the file, and is unchanged otherwise
    msg = 'none'
    read(blank, *, iostat=ios, iomsg=msg) c1
    if (.not. is_iostat_end(ios) .or. msg == 'none' .or. msg == '') error stop 44
    msg = 'none'
    read(blank, *, iostat=ios, iomsg=msg) c
    if (.not. is_iostat_end(ios) .or. msg == 'none' .or. msg == '') error stop 45
    msg = 'none'
    rec = 'a'
    read(rec, *, iostat=ios, iomsg=msg) c1
    if (ios /= 0 .or. msg /= 'none') error stop 46

    print *, "ok"
end program
