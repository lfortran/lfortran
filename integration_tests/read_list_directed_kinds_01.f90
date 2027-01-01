! End of the file and null values in a list-directed READ of integer(1),
! integer(2), integer(16), real(16) and complex(16) items from an internal file.
program read_list_directed_kinds_01
    implicit none
    character(24) :: blank, short, null, lead, cnull, cshort, clead
    integer :: ios
    integer(1) :: i1, i12
    integer(2) :: i2, i22
    integer(16) :: i16, i162, i16a(3)
    real(16) :: r16, r162, r16a(3)
    complex(16) :: c16, c162, c16a(3)

    blank = ''
    short = '1 2'
    null = '1,,3'
    lead = ',2'
    cshort = '(1,1) (2,2)'
    cnull = '(1,1),,(3,3)'
    clead = ',(2,2)'

    ! integer(1)
    i1 = 7
    read(blank, *, iostat=ios) i1
    if (ios >= 0) error stop 1
    if (i1 /= 7) error stop 2
    read(lead, *) i1, i12
    if (i1 /= 7 .or. i12 /= 2) error stop 3

    ! integer(2)
    i2 = 7
    read(blank, *, iostat=ios) i2
    if (ios >= 0) error stop 4
    if (i2 /= 7) error stop 5
    read(lead, *) i2, i22
    if (i2 /= 7 .or. i22 /= 2) error stop 6

    ! integer(16)
    i16 = 7
    i16a = 7
    read(blank, *, iostat=ios) i16
    if (ios >= 0) error stop 7
    if (i16 /= 7) error stop 8
    read(blank, *, iostat=ios) i16a
    if (ios >= 0) error stop 9
    if (any(i16a /= 7)) error stop 10
    read(short, *, iostat=ios) i16a
    if (ios >= 0) error stop 11
    if (any(i16a /= [1, 2, 7])) error stop 12
    i16a = 7
    read(null, *) i16a
    if (any(i16a /= [1, 7, 3])) error stop 13
    read(lead, *) i16, i162
    if (i16 /= 7 .or. i162 /= 2) error stop 14
    i16a = 7
    read(lead, *) i16a(1:2)
    if (any(i16a /= [7, 2, 7])) error stop 15

    ! real(16)
    r16 = 7
    r16a = 7
    read(blank, *, iostat=ios) r16
    if (ios >= 0) error stop 16
    if (r16 /= 7) error stop 17
    read(blank, *, iostat=ios) r16a
    if (ios >= 0) error stop 18
    if (any(r16a /= 7)) error stop 19
    read(short, *, iostat=ios) r16a
    if (ios >= 0) error stop 20
    if (any(r16a /= [1, 2, 7])) error stop 21
    r16a = 7
    read(null, *) r16a
    if (any(r16a /= [1, 7, 3])) error stop 22
    read(lead, *) r16, r162
    if (r16 /= 7 .or. r162 /= 2) error stop 23
    r16a = 7
    read(lead, *) r16a(1:2)
    if (any(r16a /= [7, 2, 7])) error stop 24

    ! complex(16)
    c16 = 7
    c16a = 7
    read(blank, *, iostat=ios) c16
    if (ios >= 0) error stop 25
    if (c16 /= 7) error stop 26
    read(blank, *, iostat=ios) c16a
    if (ios >= 0) error stop 27
    if (any(c16a /= 7)) error stop 28
    read(cshort, *, iostat=ios) c16a
    if (ios >= 0) error stop 29
    if (any(c16a /= [(1, 1), (2, 2), (7, 0)])) error stop 30
    c16a = 7
    read(cnull, *) c16a
    if (any(c16a /= [(1, 1), (7, 0), (3, 3)])) error stop 31
    read(clead, *) c16, c162
    if (c16 /= 7 .or. c162 /= (2, 2)) error stop 32
    c16a = 7
    read(clead, *) c16a(1:2)
    if (any(c16a /= [(7, 0), (2, 2), (7, 0)])) error stop 33

    print *, "ok"
end program
