! F2023 R1307: the L edit descriptor requires a width
program format_l_width_f23_01
    implicit none
    print 10, .true.
    print 20, 1, .true.
    print 30, .true.
10  format (l)
20  format (i5, 2(1x, l), "l")
30  format ("l", 'l', 1hl, tl1, 2l3, l 4)
end program
