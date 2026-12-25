! The items of an output list are evaluated in order: an item before an implied
! DO loop sees the variable of the loop as it was before the statement, and an
! item after the loop sees the value that the loop leaves.
program implied_do_item_order_01
    use iso_c_binding, only: c_associated, c_loc
    implicit none
    type :: pair
        integer :: n
    end type
    type(pair) :: pairs(3) = [pair(1), pair(2), pair(3)]
    character(3) :: names(6) = ['one', 'two', 'thr', 'fou', 'fiv', 'six']
    integer :: k(6) = [10, 20, 30, 40, 50, 60]
    integer :: a(3, 2) = reshape([1, 2, 3, 4, 5, 6], [3, 2])
    integer :: i, j, l, n, v(9), u
    integer, target :: t
    integer(1) :: b
    character(9) :: formats(3) = ['(i4,3i3)', '(i5,3i3)', '(i6,3i3)']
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

    ! The bounds use the variable of an earlier loop, also of a nested one
    l = 1
    j = 2
    write (s, '(20i3)') ((i*j, j=1, 4), i=1, 2), (l, l=1, j), k(l)
    if (s /= '  1  2  3  4  2  4  6  8  1  2  3  4  5 60') error stop 11
    j = 2
    write (s, '(20i3)') (j, j=second(1), n), (l, l=1, j), l
    if (s /= '  2  3  1  2  3  4  5') error stop 12

    ! The bounds use the variable of the loop itself
    j = 2
    write (s, '(20i3)') (pairs(1:j)%n, max(j, 3), j=j, 3), j
    if (s /= '  1  2  3  1  2  3  3  4') error stop 21

    ! The distance of the bounds is outside the range of the variable
    write (s, '(4i5)') (b, b=1_1, 100_1, 50_1), b
    if (s /= '    1   51  101') error stop 13
    write (s, '(4i5)') (b, b=100_1, -100_1, -110_1), b
    if (s /= '  100  -10 -120') error stop 14
    write (s, '(4i11)') (j, j=1, 2000000000, 1000000000), j
    if (s /= '          1 1000000001 2000000001') error stop 15

    ! The address of the variable
    t = 2
    write (s, '(l2,4i3)') c_associated(c_loc(t), c_loc(t)), t, (t, t=1, 2), t
    if (s /= ' T  2  1  2  3') error stop 16

    ! The format, the unit and REC= use the variable as before the statement
    j = 2
    write (s, formats(j)) j, (k(j), j=1, n)
    if (s /= '    2 10 20 30') error stop 17
    formats = ' '
    j = 2
    write (formats(j), '(3i3)') (k(j), j=1, n)
    if (formats(1) /= ' ' .or. formats(2) /= ' 10 20 30' .or. formats(3) /= ' ') error stop 18
    open (newunit=u, access='direct', form='unformatted', recl=16, status='scratch')
    do i = 1, 5
        write (u, rec=i) 0, 0, 0, 0
    end do
    j = 2
    write (u, rec=j) (k(j), j=1, n), j
    read (u, rec=2) v(1:4)
    if (any(v(1:4) /= [10, 20, 30, 4])) error stop 19
    read (u, rec=4) v(1:4)
    if (any(v(1:4) /= 0)) error stop 20
    close (u)

    i = 2
    j = 2
    print '(a,3i3)', names(j), (a(j, i), j=1, n)
contains

    pure integer function second(i)
        integer, intent(in) :: i
        second = i + 1
    end function
end program
