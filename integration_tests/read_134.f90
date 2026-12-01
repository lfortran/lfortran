program read_134
    ! An array section in a run-time implied DO is read in element order,
    ! and the READ finishes its record. A dependent implied DO that consumes
    ! the last record still succeeds when that record has no newline.
    implicit none
    integer :: u, i, n, b, m, k, ios
    integer :: a(2, 2)

    a = 0
    n = 2
    b = 0
    open(newunit=u, status='scratch')
    write(u, '(4i3)') 1, 2, 3, 4, 9
    rewind(u)
    read(u, '(4i3)') (a(i, :), i=1, n)
    read(u, '(i3)') b
    if (a(1, 1) /= 1) error stop 1
    if (a(1, 2) /= 2) error stop 2
    if (a(2, 1) /= 3) error stop 3
    if (a(2, 2) /= 4) error stop 4
    if (b /= 9) error stop 5
    close(u)

    open(newunit=u, status='scratch', form='formatted')
    write(u, '(a)', advance='no') '1 5'
    rewind(u)
    m = 0
    k = 0
    ios = -99
    read(u, '(2i2)', iostat=ios) m, (k, i=1, m)
    if (ios /= 0) error stop 6
    if (m /= 1) error stop 7
    if (k /= 5) error stop 8
    close(u)
end program
