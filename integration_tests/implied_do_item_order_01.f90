! The items of an output list are evaluated in order: an item before an implied
! DO loop sees the variable of the loop as it was before the statement, and an
! item after the loop sees the value that the loop leaves.
program implied_do_item_order_01
    implicit none
    character(3) :: names(6) = ['one', 'two', 'thr', 'fou', 'fiv', 'six']
    integer :: k(6) = [10, 20, 30, 40, 50, 60]
    integer :: a(3, 2) = reshape([1, 2, 3, 4, 5, 6], [3, 2])
    integer :: i, j, n, v(9), u
    character(60) :: s
    i = 2
    n = 3

    ! Before the loop: the item itself, a subscript, an expression, and after it
    j = 2
    write (s, '(a3,2i3,i4,3i2,i3,i2)') names(j), k(j), j, -k(j + 1), (a(j, i), j=1, n), k(j), j
    if (s /= 'two 20  2 -30 4 5 6 40 4') error stop 1
    if (j /= 4) error stop 2

    ! Two loops with the same variable, and an item between them
    j = 5
    write (s, '(9i3)') j, (a(j, i), j=1, n), k(j), (k(j), j=n, 1, -2), j
    if (s /= '  5  4  5  6 40 30 10 -1') error stop 3
    if (j /= -1) error stop 4

    ! The bounds and the items of another loop
    j = 2
    write (s, '(9i3)') (a(j, i), i=1, j), (k(j), j=j, n), (i*j, i=j, 5)
    if (s /= '  2  5 20 30 16 20') error stop 5

    i = 2
    ! A loop without iterations
    j = 6
    write (s, '(9i3)') k(j), (k(j), j=n, 1), k(j)
    if (s /= ' 60 30') error stop 6

    ! Items of different types, constant and variable bounds
    j = 2
    write (s, '(a3,3(i3,a4),i3)') names(j), (k(j), names(j), j=4, 6), j
    if (s /= 'two 40 fou 50 fiv 60 six  7') error stop 7
    j = 2
    write (s, '(a3,3(i3,a4),i3)') names(j), (k(j), names(j), j=4, 2*n), j
    if (s /= 'two 40 fou 50 fiv 60 six  7') error stop 8

    ! List-directed and unformatted output
    j = 2
    write (s, *) k(j), (a(j, i), j=1, n), k(j)
    read (s, *) v(1:5)
    if (any(v(1:5) /= [20, 4, 5, 6, 40])) error stop 9
    open (newunit=u, form='unformatted', status='scratch')
    j = 3
    write (u) k(j), (a(j, i), j=1, n), k(j)
    rewind (u)
    read (u) v(1:5)
    close (u)
    if (any(v(1:5) /= [30, 4, 5, 6, 40])) error stop 10

    j = 2
    print '(a,3i3)', names(j), (a(j, i), j=1, n)
end program
