! An output implied DO loop with literal bounds, items of different types and
! more than 1000 values, also for backends that cannot store the items.
program implied_do_mixed_items_05
    implicit none
    integer :: i, j
    print *, (i, 0.5*i, i=1, 600)
    print '(i5,f7.1)', (i, 0.5*i, i=1, 600)
    write (*, '(i5,2f7.1)') (i, (0.5*i*j, j=1, 2), i=1, 400)
end program
