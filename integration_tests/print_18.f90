program print_18
    implicit none
    character(len=10) :: fmt = '(f6.2)'

    print '(f8.3)', 3.14159
    print '(i6.4)', 42
    print '(a, 1x, es10.3)', 'x=', 12345.678
    print '(a10)', 'right'
    print '(l3)', .true.
    print '(2f5.1)', (1.5, -2.0)

    print fmt, 2.5
    print 100, 7
100 format(i4.3)
    print '("done")'
    write(*, '(f8.3)') 3.14159
end program
