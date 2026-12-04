program read_133
    ! An advancing formatted READ whose input list is an implied DO with a
    ! run-time bound finishes that record, for a trip count of zero or more.
    implicit none
    integer :: u, i, n, m, k, k2, k3
    integer :: ia(4)
    real :: a(3), b

    open(newunit=u, status='scratch')
    write(u, '(a)') '   1.5   2.5   9.9   8.8'
    write(u, '(a)') '   3.5'
    do n = 0, 3
        rewind(u)
        a = 0
        read(u, '(4f6.1)') (a(i), i = 1, n)
        read(u, '(f6.1)') b
        if (abs(b - 3.5) > 1.0e-5) error stop 1
        if (n >= 1 .and. abs(a(1) - 1.5) > 1.0e-5) error stop 2
        if (n >= 2 .and. abs(a(2) - 2.5) > 1.0e-5) error stop 3
        if (n >= 3 .and. abs(a(3) - 9.9) > 1.0e-5) error stop 4
        if (n < 1 .and. a(1) /= 0.0) error stop 5
        if (n < 2 .and. a(2) /= 0.0) error stop 6
        if (n < 3 .and. a(3) /= 0.0) error stop 7
    end do
    close(u)

    ! The original empty tail: the next records are 8 and 9, not blanks then 8.
    open(newunit=u, status='scratch')
    write(u, '(a)') ' 7'
    write(u, '(a)') ' 8'
    write(u, '(a)') ' 9'
    rewind(u)
    ia = 0
    m = 0
    read(u, '(I2)') k, (ia(i), i = 1, m)
    read(u, '(I2)') k2
    read(u, '(I2)') k3
    if (k /= 7 .or. k2 /= 8 .or. k3 /= 9) error stop 8
    if (any(ia /= 0)) error stop 9
    close(u)

    ! A positive trip count, with a leading item the bound does not use.
    ! (4I2) does not revert, so the leftover field stays in this record.
    open(newunit=u, status='scratch')
    write(u, '(a)') ' 1 2 3 9'
    write(u, '(a)') ' 4'
    rewind(u)
    ia = 0
    m = 2
    read(u, '(4I2)') k, (ia(i), i = 1, m)
    read(u, '(I2)') k2
    if (k /= 1 .or. ia(1) /= 2 .or. ia(2) /= 3 .or. k2 /= 4) error stop 10
    close(u)

    ! The bound is a value read earlier in the same statement.
    open(newunit=u, status='scratch')
    write(u, '(a)') ' 2 5 6 8'
    write(u, '(a)') ' 7'
    rewind(u)
    ia = -1
    read(u, '(4I2)') n, (ia(i), i = 1, n)
    read(u, '(I2)') k
    if (n /= 2 .or. ia(1) /= 5 .or. ia(2) /= 6 .or. k /= 7) error stop 11
    if (ia(3) /= -1) error stop 12
    close(u)

    ! A constant-bound implied DO and an array section already finish the record.
    open(newunit=u, status='scratch')
    write(u, '(a)') ' 7'
    write(u, '(a)') ' 8'
    rewind(u)
    ia = 0
    read(u, '(I2)') k, (ia(i), i = 1, 0)
    read(u, '(I2)') k2
    if (k /= 7 .or. k2 /= 8) error stop 13
    rewind(u)
    ia = 0
    read(u, '(I2)') (ia(i), i = 1, 1)
    read(u, '(I2)') k
    if (ia(1) /= 7 .or. k /= 8) error stop 14
    rewind(u)
    n = 1
    ia = 0
    read(u, '(I2)') ia(1:n)
    read(u, '(I2)') k
    if (ia(1) /= 7 .or. k /= 8) error stop 15
    close(u)
end program
