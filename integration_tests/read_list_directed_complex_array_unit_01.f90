! In a list-directed READ from a character array, a complex constant can
! continue in the next record before and after each of its parts.
program read_list_directed_complex_array_unit_01
    implicit none
    character(4) :: u(4)
    complex(4) :: z(2), z1, z2
    complex(8) :: d(2), d1, d2
    complex(16) :: q(2), q1, q2
    integer :: n, ios

    ! After the comma
    u = ['(1, ', '2)  ', '(3, ', '4)  ']
    read(u, *) z
    if (any(z /= [(1, 2), (3, 4)])) error stop 1
    read(u, *) z1, z2
    if (z1 /= (1, 2) .or. z2 /= (3, 4)) error stop 2
    read(u, *) d
    if (any(d /= [(1, 2), (3, 4)])) error stop 3
    read(u, *) d1, d2
    if (d1 /= (1, 2) .or. d2 /= (3, 4)) error stop 4
    read(u, *) q
    if (any(q /= [(1, 2), (3, 4)])) error stop 5
    read(u, *) q1, q2
    if (q1 /= (1, 2) .or. q2 /= (3, 4)) error stop 6

    ! Before the comma
    u = ['(1  ', ',2) ', '(345', ',4) ']
    read(u, *) z
    if (any(z /= [(1, 2), (345, 4)])) error stop 7
    read(u, *) d1, d2
    if (d1 /= (1, 2) .or. d2 /= (345, 4)) error stop 8
    read(u, *) q
    if (any(q /= [(1, 2), (345, 4)])) error stop 9

    ! After the opening and before the closing parenthesis, and a blank record
    u = ['(   ', '1,2 ', '    ', ') 5 ']
    read(u, *) z1, n
    if (z1 /= (1, 2) .or. n /= 5) error stop 10
    read(u, *) d1, n
    if (d1 /= (1, 2) .or. n /= 5) error stop 11
    read(u, *) q1, n
    if (q1 /= (1, 2) .or. n /= 5) error stop 12

    ! The constant of a repeat
    u = ['2*(1', ',2) ', '7   ', '    ']
    read(u, *) z, n
    if (any(z /= (1, 2)) .or. n /= 7) error stop 13
    read(u, *) d1, d2, n
    if (d1 /= (1, 2) .or. d2 /= (1, 2) .or. n /= 7) error stop 14

    ! A part cannot continue in the next record
    u = ['(112', '34,5', ')   ', '    ']
    read(u, *, iostat=ios) z1
    if (ios <= 0) error stop 15
    read(u, *, iostat=ios) d
    if (ios <= 0) error stop 16
    read(u, *, iostat=ios) q1
    if (ios <= 0) error stop 17

    print *, "ok"
end program
