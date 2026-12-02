program read_implied_do_kind_1
    ! READ implied DO whose loop variable has a different integer kind than
    ! its runtime bounds and increment
    implicit none
    integer :: u, n, a(6), b(2,4)
    integer(8) :: i, j, n8
    integer(2) :: k
    integer :: m, nr

    n = 6
    open(newunit=u, status='scratch')
    write(u, *) 1, 2, 3, 4
    write(u, *) 10, 30, 50
    write(u, *) 60, 50, 40, 30, 20, 10
    write(u, *) 7, 8, 9
    write(u, *) 11, 22, 33
    write(u, *) 5, 6, 7
    write(u, *) 4, 11, 12
    rewind(u)

    ! integer(8) loop variable, default integer bounds, unit increment,
    ! 2D array item
    b = 0
    read(u, *) (b(1,j), j=1, n-2)
    if (any(b(1,:) /= [1, 2, 3, 4])) error stop 1
    if (any(b(2,:) /= 0)) error stop 2
    if (j /= 5) error stop 3

    ! non-unit increment
    a = 0
    read(u, *) (a(i), i=1, n, 2)
    if (any(a /= [10, 0, 30, 0, 50, 0])) error stop 4
    if (i /= 7) error stop 5

    ! negative increment
    a = 0
    read(u, *) (a(i), i=n, 1, -1)
    if (any(a /= [10, 20, 30, 40, 50, 60])) error stop 6
    if (i /= 0) error stop 7

    ! negative non-unit increment held in a default integer variable
    a = 0
    m = -2
    read(u, *) (a(i), i=n, 1, m)
    if (any(a /= [0, 9, 0, 8, 0, 7])) error stop 8
    if (i /= 0) error stop 9

    ! integer(2) loop variable, default integer bounds
    a = 0
    read(u, *) (a(k), k=2, n, 2)
    if (any(a /= [0, 11, 0, 22, 0, 33])) error stop 10
    if (k /= 8) error stop 11

    ! default integer loop variable, integer(8) bounds
    a = 0
    n8 = 6
    read(u, *) (a(m), m=1, n8, 2_8)
    if (any(a /= [5, 0, 6, 0, 7, 0])) error stop 12
    if (m /= 7) error stop 13

    ! default integer loop variable, integer(8) end, unit increment, after
    ! another item (#18303)
    a = 0
    nr = 0
    n8 = 2
    read(u, *) nr, (a(m), m=1, n8)
    if (nr /= 4) error stop 14
    if (any(a /= [11, 12, 0, 0, 0, 0])) error stop 15
    close(u)
    print *, "ok"
end program
