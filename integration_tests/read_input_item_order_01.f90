program read_input_item_order_01
    ! Fortran left-to-right input-item processing (F2018 12.6.4.5.2):
    ! earlier input items must be read before later items' subscripts,
    ! array section bounds, or implied-DO bounds are evaluated.
    implicit none
    integer :: is, ia, n, m, i, j, ios, u
    real(8) :: mom(3, 2, 2), a(5), x(4), mat(3, 3)
    character(len=80) :: str
    character(len=20) :: lines(2)
    character(len=*), parameter :: txt_file = "read_input_item_order_01.txt"
    character(len=*), parameter :: bin_file = "read_input_item_order_01.bin"

    ! 1. Internal list-directed: array section subscripted by earlier items
    mom = 0.0d0
    is = 1; ia = 1
    str = "1 2  0.0 0.0 -1.0"
    read(str, *) is, ia, mom(:, ia, is)
    if (is /= 1 .or. ia /= 2) error stop 1
    if (abs(mom(3, 2, 1) - (-1.0d0)) > 1.0d-12) error stop 2
    if (abs(mom(3, 1, 1)) > 1.0d-12) error stop 3

    ! 2. Internal list-directed: slice upper bound from earlier item (n < size)
    a = -9.0d0
    n = 5
    str = "3  1.5 2.5 3.5"
    read(str, *) n, a(1:n)
    if (n /= 3) error stop 4
    if (any(abs(a(1:3) - [1.5d0, 2.5d0, 3.5d0]) > 1.0d-12)) error stop 5
    if (any(abs(a(4:5) - (-9.0d0)) > 1.0d-12)) error stop 6

    ! 2b. Zero-trip slice bound from earlier item
    a = -9.0d0
    n = 4
    str = "0"
    read(str, *) n, a(1:n)
    if (n /= 0) error stop 7
    if (any(abs(a - (-9.0d0)) > 1.0d-12)) error stop 8

    ! 3. Internal list-directed: scalar array item subscripted by earlier item
    x = 0.0d0
    i = 1
    str = "3  4.25"
    read(str, *) i, x(i)
    if (i /= 3) error stop 9
    if (abs(x(3) - 4.25d0) > 1.0d-12 .or. abs(x(1)) > 1.0d-12) error stop 10

    ! 4. Internal list-directed: 2D array section with bounds from earlier items
    mat = 0.0d0
    n = 1; m = 1
    str = "2 2  1.0 2.0 3.0 4.0"
    read(str, *) n, m, mat(1:n, 1:m)
    if (n /= 2 .or. m /= 2) error stop 11
    if (abs(mat(1,1) - 1.0d0) > 1.0d-12 .or. abs(mat(2,1) - 2.0d0) > 1.0d-12 .or. &
        abs(mat(1,2) - 3.0d0) > 1.0d-12 .or. abs(mat(2,2) - 4.0d0) > 1.0d-12) error stop 12
    if (abs(mat(3,1)) > 1.0d-12 .or. abs(mat(1,3)) > 1.0d-12) error stop 13

    ! 5. Internal list-directed with iostat=
    mom = 0.0d0
    is = 1; ia = 1; ios = -1
    str = "2 1  1.0 2.0 3.0"
    read(str, *, iostat=ios) is, ia, mom(:, ia, is)
    if (ios /= 0) error stop 14
    if (any(abs(mom(:, 1, 2) - [1.0d0, 2.0d0, 3.0d0]) > 1.0d-12)) error stop 15

    ! 6. Internal formatted: array section subscripted by earlier items
    mom = 0.0d0
    is = 1; ia = 1
    str = " 1 2  0.0  0.0 -1.0"
    read(str, '(2I2, 3F5.1)') is, ia, mom(:, ia, is)
    if (is /= 1 .or. ia /= 2) error stop 16
    if (abs(mom(3, 2, 1) - (-1.0d0)) > 1.0d-12) error stop 17
    if (abs(mom(3, 1, 1)) > 1.0d-12) error stop 18

    ! 7. Internal formatted: scalar array item subscripted by earlier item
    x = 0.0d0
    i = 1
    str = " 4  7.5"
    read(str, '(I2, F5.1)') i, x(i)
    if (i /= 4) error stop 19
    if (abs(x(4) - 7.5d0) > 1.0d-12 .or. abs(x(1)) > 1.0d-12) error stop 20

    ! 8. Internal formatted: slice bound from earlier item (n < size)
    a = -5.0d0
    n = 5
    str = " 2  1.5  2.5"
    read(str, '(I2, 3F5.1)') n, a(1:n)
    if (n /= 2) error stop 21
    if (any(abs(a(1:2) - [1.5d0, 2.5d0]) > 1.0d-12)) error stop 22
    if (any(abs(a(3:5) - (-5.0d0)) > 1.0d-12)) error stop 23

    ! 9. Internal formatted: 2D array section with bounds from earlier items
    mat = 0.0d0
    n = 1; m = 1
    str = " 2 2  1.0  2.0  3.0  4.0"
    read(str, '(2I2, 4F5.1)') n, m, mat(1:n, 1:m)
    if (n /= 2 .or. m /= 2) error stop 24
    if (abs(mat(1,1) - 1.0d0) > 1.0d-12 .or. abs(mat(2,1) - 2.0d0) > 1.0d-12 .or. &
        abs(mat(1,2) - 3.0d0) > 1.0d-12 .or. abs(mat(2,2) - 4.0d0) > 1.0d-12) error stop 25

    ! 10. Internal formatted: implied-DO with bound from earlier item (n < size)
    a = -3.0d0
    n = 5
    str = " 3  2.0  4.0  6.0"
    read(str, '(I2, 3F5.1)') n, (a(j), j = 1, n)
    if (n /= 3) error stop 26
    if (any(abs(a(1:3) - [2.0d0, 4.0d0, 6.0d0]) > 1.0d-12)) error stop 27
    if (any(abs(a(4:5) - (-3.0d0)) > 1.0d-12)) error stop 28

    ! 11. Internal formatted with iostat= (success and EOF)
    mom = 0.0d0
    is = 1; ia = 1; ios = -1
    str = " 2 2  4.0  5.0  6.0"
    read(str, '(2I2, 3F5.1)', iostat=ios) is, ia, mom(:, ia, is)
    if (ios /= 0) error stop 29
    if (any(abs(mom(:, 2, 2) - [4.0d0, 5.0d0, 6.0d0]) > 1.0d-12)) error stop 30

    str = "xx"
    is = 0; ia = 0; ios = 0
    read(str, '(2I2, 3F5.1)', iostat=ios) is, ia, mom(:, ia, is)
    if (ios <= 0) error stop 31

    ! 12. Internal character array formatted read with slash
    a = -1.0d0
    n = 5
    lines(1) = " 2"
    lines(2) = "  8.5  9.5"
    read(lines, '(I2 / 3F5.1)') n, a(1:n)
    if (n /= 2) error stop 32
    if (any(abs(a(1:2) - [8.5d0, 9.5d0]) > 1.0d-12)) error stop 33
    if (any(abs(a(3:5) - (-1.0d0)) > 1.0d-12)) error stop 34

    ! 13. External file unit: list-directed and formatted
    open(newunit=u, file=txt_file, status="replace", action="write")
    write(u, '(A)') "1 2 0.0 0.0 -1.0"
    write(u, '(A)') "3 10.0 20.0 30.0"
    write(u, '(A)') "2 9.25"
    write(u, '(A)') " 1 2  0.0  0.0 -1.0"
    write(u, '(A)') " 3  6.5"
    write(u, '(A)') " 2  1.5  2.5"
    write(u, '(A)') "99"
    close(u)

    open(newunit=u, file=txt_file, status="old", action="read")
    mom = 0.0d0; is = 1; ia = 1
    read(u, *) is, ia, mom(:, ia, is)
    if (is /= 1 .or. ia /= 2 .or. abs(mom(3, 2, 1) - (-1.0d0)) > 1.0d-12) error stop 35

    a = -7.0d0; n = 5
    read(u, *) n, a(1:n)
    if (n /= 3 .or. any(abs(a(1:3) - [10.0d0, 20.0d0, 30.0d0]) > 1.0d-12)) error stop 36
    if (any(abs(a(4:5) - (-7.0d0)) > 1.0d-12)) error stop 37

    x = 0.0d0; i = 1
    read(u, *) i, x(i)
    if (i /= 2 .or. abs(x(2) - 9.25d0) > 1.0d-12) error stop 38

    mom = 0.0d0; is = 1; ia = 1
    read(u, '(2I2, 3F5.1)') is, ia, mom(:, ia, is)
    if (is /= 1 .or. ia /= 2 .or. abs(mom(3, 2, 1) - (-1.0d0)) > 1.0d-12) error stop 39
    if (abs(mom(3, 1, 1)) > 1.0d-12) error stop 40

    x = 0.0d0; i = 1
    read(u, '(I2, F5.1)') i, x(i)
    if (i /= 3 .or. abs(x(3) - 6.5d0) > 1.0d-12) error stop 41

    a = -4.0d0; n = 5
    read(u, '(I2, 3F5.1)') n, a(1:n)
    if (n /= 2 .or. any(abs(a(1:2) - [1.5d0, 2.5d0]) > 1.0d-12)) error stop 42
    if (any(abs(a(3:5) - (-4.0d0)) > 1.0d-12)) error stop 43

    ! Verify the previous formatted read properly advanced past its record
    read(u, *) n
    if (n /= 99) error stop 44
    close(u, status="delete")

    ! 14. External file unit: unformatted
    open(newunit=u, file=bin_file, form="unformatted", status="replace", action="write")
    write(u) 3, [1.25d0, 2.25d0, 3.25d0]
    write(u) 1, 2, [0.0d0, 0.0d0, -1.0d0]
    close(u)

    open(newunit=u, file=bin_file, form="unformatted", status="old", action="read")
    a = -2.0d0; n = 5
    read(u) n, a(1:n)
    if (n /= 3 .or. any(abs(a(1:3) - [1.25d0, 2.25d0, 3.25d0]) > 1.0d-12)) error stop 45
    if (any(abs(a(4:5) - (-2.0d0)) > 1.0d-12)) error stop 46

    mom = 0.0d0; is = 1; ia = 1
    read(u) is, ia, mom(:, ia, is)
    if (is /= 1 .or. ia /= 2 .or. abs(mom(3, 2, 1) - (-1.0d0)) > 1.0d-12) error stop 47
    if (abs(mom(3, 1, 1)) > 1.0d-12) error stop 48
    close(u, status="delete")

    print *, "ok"
end program
