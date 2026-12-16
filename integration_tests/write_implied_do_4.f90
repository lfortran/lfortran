program write_implied_do_4
    implicit none
    integer :: nat, na, ipol, i, j, n, m, u, ios
    character(len=6) :: atm(2)
    integer :: ityp(2)
    real(8) :: tau(3, 2)
    character(len=2) :: lab(2)
    real :: x(2, 2)
    character(len=100) :: buf1(1), buf2(2), line
    character(len=20) :: sbuf(2)
    character(len=2) :: rlab1, rlab2
    real :: rx1, rx2, rx3, rx4

    atm(1) = 'Si    '
    atm(2) = 'O     '
    ityp(1) = 1
    ityp(2) = 2
    tau(:, 1) = [0.0d0, 0.25d0, 0.5d0]
    tau(:, 2) = [0.75d0, 1.0d0, 1.25d0]

    ! Case 1: QE pattern to internal character array (nat = 1 and nat = 2)
    nat = 1
    write(buf1, '(6x,i4,8x,a6," tau(",i4,") = (",3f12.7,"  )")') &
        (na, atm(ityp(na)), na, (tau(ipol, na), ipol=1, 3), na=1, nat)
    if (trim(buf1(1)) /= '         1        Si     tau(   1) = (   0.0000000   0.2500000   0.5000000  )') error stop 1

    nat = 2
    write(buf2, '(6x,i4,8x,a6," tau(",i4,") = (",3f12.7,"  )")') &
        (na, atm(ityp(na)), na, (tau(ipol, na), ipol=1, 3), na=1, nat)
    if (trim(buf2(1)) /= '         1        Si     tau(   1) = (   0.0000000   0.2500000   0.5000000  )') error stop 2
    if (trim(buf2(2)) /= '         2        O      tau(   2) = (   0.7500000   1.0000000   1.2500000  )') error stop 3

    ! Case 2: QE pattern to external scratch file (nat = 1 and nat = 2)
    open(newunit=u, status='scratch', action='readwrite')
    nat = 1
    write(u, '(6x,i4,8x,a6," tau(",i4,") = (",3f12.7,"  )")') &
        (na, atm(ityp(na)), na, (tau(ipol, na), ipol=1, 3), na=1, nat)
    nat = 2
    write(u, '(6x,i4,8x,a6," tau(",i4,") = (",3f12.7,"  )")') &
        (na, atm(ityp(na)), na, (tau(ipol, na), ipol=1, 3), na=1, nat)
    rewind(u)
    read(u, '(a)') line
    if (trim(line) /= '         1        Si     tau(   1) = (   0.0000000   0.2500000   0.5000000  )') error stop 4
    read(u, '(a)') line
    if (trim(line) /= '         1        Si     tau(   1) = (   0.0000000   0.2500000   0.5000000  )') error stop 5
    read(u, '(a)') line
    if (trim(line) /= '         2        O      tau(   2) = (   0.7500000   1.0000000   1.2500000  )') error stop 6
    read(u, '(a)', iostat=ios) line
    if (ios >= 0) error stop 7
    close(u)

    ! Case 3: Row-label pattern with constant inner bound (#14611)
    lab = ['r1', 'r2']
    x = reshape([1.1, 2.1, 1.2, 2.2], [2, 2])
    n = 2
    write(sbuf, '(a,2f4.1)') (lab(i), (x(i, j), j=1, 2), i=1, n)
    if (trim(sbuf(1)) /= 'r1 1.1 1.2') error stop 8
    if (trim(sbuf(2)) /= 'r2 2.1 2.2') error stop 9

    ! Case 4: Row-label pattern with runtime outer AND runtime inner bounds
    n = 2
    m = 2
    open(newunit=u, status='scratch', action='readwrite')
    write(u, '(a,2f4.1)') (lab(i), (x(i, j), j=1, m), i=1, n)
    rewind(u)
    read(u, '(a)') line
    if (trim(line) /= 'r1 1.1 1.2') error stop 10
    read(u, '(a)') line
    if (trim(line) /= 'r2 2.1 2.2') error stop 11
    read(u, '(a)', iostat=ios) line
    if (ios >= 0) error stop 12
    close(u)

    ! Case 5: List-directed output with nested implied-do and runtime outer bound
    open(newunit=u, status='scratch', action='readwrite')
    write(u, *) (lab(i), (x(i, j), j=1, 2), i=1, n)
    rewind(u)
    read(u, *) rlab1, rx1, rx2, rlab2, rx3, rx4
    if (rlab1 /= 'r1' .or. rlab2 /= 'r2') error stop 13
    if (abs(rx1 - 1.1) > 1e-5 .or. abs(rx2 - 1.2) > 1e-5) error stop 14
    if (abs(rx3 - 2.1) > 1e-5 .or. abs(rx4 - 2.2) > 1e-5) error stop 15
    close(u)
end program
