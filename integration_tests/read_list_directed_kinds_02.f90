! End of the file and null values in a list-directed READ of real(10) and
! complex(10) items from an internal file.
program read_list_directed_kinds_02
    implicit none
    character(24) :: blank, short, null, lead, cnull, cshort, clead
    integer :: ios
    real(10) :: r10, r102, r10a(3)
    complex(10) :: c10, c102, c10a(3)

    blank = ''
    short = '1 2'
    null = '1,,3'
    lead = ',2'
    cshort = '(1,1) (2,2)'
    cnull = '(1,1),,(3,3)'
    clead = ',(2,2)'

    ! real(10)
    r10 = 7
    r10a = 7
    read(blank, *, iostat=ios) r10
    if (ios >= 0) error stop 1
    if (r10 /= 7) error stop 2
    read(blank, *, iostat=ios) r10a
    if (ios >= 0) error stop 3
    if (any(r10a /= 7)) error stop 4
    read(short, *, iostat=ios) r10a
    if (ios >= 0) error stop 5
    if (any(r10a /= [1, 2, 7])) error stop 6
    r10a = 7
    read(null, *) r10a
    if (any(r10a /= [1, 7, 3])) error stop 7
    read(lead, *) r10, r102
    if (r10 /= 7 .or. r102 /= 2) error stop 8
    r10a = 7
    read(lead, *) r10a(1:2)
    if (any(r10a /= [7, 2, 7])) error stop 9

    ! complex(10)
    c10 = 7
    c10a = 7
    read(blank, *, iostat=ios) c10
    if (ios >= 0) error stop 10
    if (c10 /= 7) error stop 11
    read(blank, *, iostat=ios) c10a
    if (ios >= 0) error stop 12
    if (any(c10a /= 7)) error stop 13
    read(cshort, *, iostat=ios) c10a
    if (ios >= 0) error stop 14
    if (any(c10a /= [(1, 1), (2, 2), (7, 0)])) error stop 15
    c10a = 7
    read(cnull, *) c10a
    if (any(c10a /= [(1, 1), (7, 0), (3, 3)])) error stop 16
    read(clead, *) c10, c102
    if (c10 /= 7 .or. c102 /= (2, 2)) error stop 17
    c10a = 7
    read(clead, *) c10a(1:2)
    if (any(c10a /= [(7, 0), (2, 2), (7, 0)])) error stop 18

    print *, "ok"
end program
