program read_136
    ! An external formatted READ of scalar items followed by an implied DO
    ! with a run-time bound reads the array with its own edit descriptors
    ! and leaves the file at the next record (#19503).
    implicit none
    integer :: u, i, n, k, id1, id2
    real :: x(3), r

    open(newunit=u, status='scratch')
    write(u, '(a)') '  7   1.5   2.5   3.5'
    write(u, '(a)') '  7  8   1.5   2.5   3.5'
    write(u, '(a)') '  9 10   4.5   5.5   6.5'
    write(u, '(a)') ' 7.   1.5   2.5   3.5'
    write(u, '(a)') '  6   7.5   8.5   9.5'
    write(u, '(a)') ' 42'
    rewind(u)
    n = 3

    x = 0
    read(u, '(I3,3F6.1)') k, (x(i), i = 1, n)
    if (k /= 7) error stop 1
    if (any(x /= [1.5, 2.5, 3.5])) error stop 2

    x = 0
    read(u, '(2I3,3F6.1)') id1, id2, (x(i), i = 1, n)
    if (id1 /= 7 .or. id2 /= 8) error stop 3
    if (any(x /= [1.5, 2.5, 3.5])) error stop 4

    x = 0
    read(u, '(2I3,3F6.1)') id1, id2, (x(i), i = 1, n)
    if (id1 /= 9 .or. id2 /= 10) error stop 5
    if (any(x /= [4.5, 5.5, 6.5])) error stop 6

    x = 0
    read(u, '(F3.0,3F6.1)') r, (x(i), i = 1, n)
    if (r /= 7.0) error stop 7
    if (any(x /= [1.5, 2.5, 3.5])) error stop 8

    x = 0
    read(u, '(I3,F6.1,F6.1,F6.1)') k, (x(i), i = 1, n)
    if (k /= 6) error stop 9
    if (any(x /= [7.5, 8.5, 9.5])) error stop 10

    read(u, '(I3)') k
    if (k /= 42) error stop 11
    close(u)
    print *, "ok"
end program
