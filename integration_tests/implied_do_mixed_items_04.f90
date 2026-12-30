! A long output implied DO loop with literal bounds and items of different
! types is not expanded into its items, which would take minutes to compile.
program implied_do_mixed_items_04
    implicit none
    integer :: i, j, u, first, last, ios
    real :: x, y
    character(20) :: lines(20000)
    character(1) :: rest

    write (lines, '(i5,1x,f7.1)') (i, 0.5*i, i=1, 20000)
    if (lines(1) /= '    1     0.5') error stop 1
    if (lines(12345) /= '12345  6172.5') error stop 2
    if (lines(20000) /= '20000 10000.0') error stop 3

    write (lines, '(i5,1x,2l1)') (i, (j > i, j=199, 200), i=20000, 1, -1)
    if (lines(1) /= '20000 FF' .or. lines(19801) /= '  200 FF') error stop 4
    if (lines(19802) /= '  199 FT' .or. lines(20000) /= '    1 TT') error stop 5

    ! One record
    open (newunit=u, status='scratch', recl=200000)
    write (u, '(*(i0,1x,f3.1,1x))') (i, 0.5, i=1, 5000)
    rewind (u)
    read (u, *) first, x, (last, y, i=2, 5000)
    if (first /= 1 .or. last /= 5000 .or. x /= 0.5 .or. y /= 0.5) error stop 6
    read (u, '(a)', iostat=ios) rest
    if (ios == 0) error stop 7
    close (u)
end program
