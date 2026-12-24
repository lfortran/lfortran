program read_142
    ! Blanks are not significant in a format specification (F2018 13.3.1),
    ! also inside the edit descriptors of a READ statement.
    implicit none
    character(len=40) :: s, fmt
    character(len=4) :: c, d
    integer :: i, j, ios, u
    real(8) :: x, y
    real(8), parameter :: tol = 1.0e-12_8

    s = '4.126478909465E-01'
    write(fmt, '(a,i4,a)') '(F', len_trim(s), '.0)'
    if (fmt /= '(F  18.0)') error stop 1
    read(s(1:len_trim(s)), fmt) x
    if (abs(x - 0.4126478909465_8) > tol) error stop 2

    read(s, '( f 1 8 . 0 )') x
    if (abs(x - 0.4126478909465_8) > tol) error stop 3

    s = '  42X7'
    read(s, '(i 4, 1 x, i 1)') i, j
    if (i /= 42 .or. j /= 7) error stop 4

    s = 'abcdefgh'
    read(s, '( t 5, a 4, t l 8, 2 a 2 )') c, d(1:2), d(3:4)
    if (c /= 'efgh' .or. d /= 'abcd') error stop 5

    s = ' 12 34'
    read(s, '(2 ( i 3 ))') i, j
    if (i /= 12 .or. j /= 34) error stop 6

    s = '12345 678'
    read(s, '(1 p, f 5 . 2, 0 p, f 4 . 1)') x, y
    if (abs(x - 12.345_8) > tol .or. abs(y - 67.8_8) > tol) error stop 7

    s = '1 2 3 4 '
    read(s, '(b z, i 4, b n, i 4)') i, j
    if (i /= 1020 .or. j /= 34) error stop 8

    s = '1.5'
    read(s, '(f   3.0)', iostat=ios) x
    if (ios /= 0 .or. abs(x - 1.5_8) > tol) error stop 9

    open(newunit=u, status='scratch', form='formatted')
    write(u, '(a)') '  1.25  2.50'
    write(u, '(a)') '  3.75  4.50'
    rewind(u)
    read(u, '(2 f 6 . 2)') x, y
    if (abs(x - 1.25_8) > tol .or. abs(y - 2.5_8) > tol) error stop 10
    read(u, 100) x, y
100 format( f 6 . 2, f 6 . 2 )
    if (abs(x - 3.75_8) > tol .or. abs(y - 4.5_8) > tol) error stop 11
    rewind(u)
    ! The format reverts to the group with its repeat count.
    read(u, '(a 2, 2 (f 4 . 2, 2 x))') c, x, y
    if (abs(x - 1.25_8) > tol .or. abs(y - 2.5_8) > tol) error stop 12
    close(u)

    ! The comma is often left out where the blank does not hide a width.
    s = ' 12.34  56.78  91.23'
    x = 0
    y = 0
    read(s, '(x 2f7.2)') x, y
    if (abs(x - 12.34_8) > tol .or. abs(y - 56.78_8) > tol) error stop 13
    read(s, '(1x 2f6.2)') x, y
    if (abs(x - 12.34_8) > tol .or. abs(y - 56.78_8) > tol) error stop 14
    read(s, '(2x 0p,f5.1)') x
    if (abs(x - 2.34_8) > tol) error stop 15
    read(s, '(s 2f7.2)') x, y
    if (abs(x - 12.34_8) > tol .or. abs(y - 56.78_8) > tol) error stop 16
    read(s, '(f7.2 e7.2)') x, y
    if (abs(x - 12.34_8) > tol .or. abs(y - 56.78_8) > tol) error stop 17
    read(s, '(d7.2 e7.2)') x, y
    if (abs(x - 12.34_8) > tol .or. abs(y - 56.78_8) > tol) error stop 18
    read(s, '(1x2f7.2)') x, y
    if (abs(x - 12.34_8) > tol .or. abs(y - 56.78_8) > tol) error stop 19
    s = '  1  2  3'
    read(s, '(1x 2(i2, 1x))') i, j
    if (i /= 1 .or. j /= 2) error stop 20
    read(s, '(rn 2i3)') i, j
    if (i /= 1 .or. j /= 2) error stop 21

    ! The exponent width of an E descriptor has no effect in input.
    s = ' 12.34  56.78  91.23'
    read(s, '(e7.2 e3, f7.2)') x, y
    if (abs(x - 12.34_8) > tol .or. abs(y - 56.78_8) > tol) error stop 22

    print *, 'ok'
end program read_142
