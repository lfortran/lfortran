! A separator with nothing before it in the first record of a list-directed
! READ from an internal file specifies a null value: the item is unchanged.
program read_list_directed_null_01
    implicit none
    character(20) :: s
    character(4) :: c1, c2, c3, c(3), u(4)
    integer :: i1, i2, i3, i(3), k, ios
    real(8) :: r1, r2, r(3)
    logical :: l1, l2, l(2)
    complex :: z1, z2, z(2)

    s = ',b'
    c1 = 'old'
    read(s, *) c1, c2
    if (c1 /= 'old' .or. c2 /= 'b') error stop 1
    c = 'old'
    read(s, *) c(1:2)
    if (c(1) /= 'old' .or. c(2) /= 'b') error stop 2
    s = ' , , b'
    c1 = 'old'
    c2 = 'old'
    read(s, *) c1, c2, c3
    if (c1 /= 'old' .or. c2 /= 'old' .or. c3 /= 'b') error stop 3
    c = 'old'
    read(s, *) c
    if (c(1) /= 'old' .or. c(2) /= 'old' .or. c(3) /= 'b') error stop 4
    s = 'a,,b'
    c = 'old'
    read(s, *) (c(k), k = 1, 3)
    if (c(1) /= 'a' .or. c(2) /= 'old' .or. c(3) /= 'b') error stop 5

    s = ',2'
    i1 = 7
    r1 = 7
    read(s, *) i1, i2
    if (i1 /= 7 .or. i2 /= 2) error stop 6
    read(s, *) r1, r2
    if (r1 /= 7 .or. r2 /= 2) error stop 7
    s = ',,3'
    i = 7
    r = 7
    read(s, *) i
    if (any(i /= [7, 7, 3])) error stop 8
    read(s, *) r
    if (any(r /= [7, 7, 3])) error stop 9
    i1 = 7
    i2 = 7
    read(s, *) i1, i2, i3
    if (any([i1, i2, i3] /= [7, 7, 3])) error stop 10
    s = ',2*4,5'
    i1 = 7
    i = 0
    read(s, *) i1, i
    if (i1 /= 7 .or. any(i /= [4, 4, 5])) error stop 11
    s = '1,,3'
    i = 7
    read(s, *) i(1), i(2), i(3)
    if (any(i /= [1, 7, 3])) error stop 12

    s = ',F'
    l1 = .true.
    l = .true.
    read(s, *) l1, l2
    if (.not. l1 .or. l2) error stop 13
    read(s, *) l
    if (.not. l(1) .or. l(2)) error stop 14
    s = ',(1,2)'
    z1 = 7
    z = 7
    read(s, *) z1, z2
    if (z1 /= (7, 0) .or. z2 /= (1, 2)) error stop 15
    read(s, *) z
    if (any(z /= [(7, 0), (1, 2)])) error stop 16

    ! A separator after the last value does not specify a null value
    s = '1,,'
    i1 = 7
    i2 = 7
    i3 = 7
    read(s, *, iostat=ios) i1, i2, i3
    if (.not. is_iostat_end(ios)) error stop 17
    if (any([i1, i2, i3] /= [1, 7, 7])) error stop 18
    s = ','
    read(s, *, iostat=ios) r1
    if (ios /= 0) error stop 19
    read(s, *, iostat=ios) r1, r2
    if (.not. is_iostat_end(ios)) error stop 20

    ! Null values in the records of a character array
    u = [character(4) :: ',', '2,', ',4', '']
    i = 7
    read(u, *) i1, i(1), i(2), i(3)
    if (any(i /= [2, 7, 4])) error stop 21
    i = 7
    read(u, *) i
    if (any(i /= [7, 2, 7])) error stop 22
    ! Only a separator in the first record can follow a null value
    u = [character(4) :: '', ',2', '3', '']
    read(u, *) i1, i2
    if (i1 /= 2 .or. i2 /= 3) error stop 23
    read(u, *) i(1:2)
    if (any(i(1:2) /= [2, 3])) error stop 24

    print *, "ok"
end program
