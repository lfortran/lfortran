! L edit descriptors without a width in a FORMAT statement (an extension)
program format_l_width_01
    implicit none
    character(12) :: s, t
    logical :: a, b
    a = .true.
    b = .false.
    write (s, 10) a, b, a
    write (t, '(l,1x,l3,a,l)') a, b, "|", a
    if (s /= t) error stop 1
    write (s, 20) 5, b
    if (s(1:7) /= "n=    5") error stop 2
    if (index(s, "F") == 0 .or. index(s, "T") /= 0) error stop 3
    print 20, 5, b
10  format (l,1x,l3,"|",l)
20  format ("n=", i5, 2l)
end program
