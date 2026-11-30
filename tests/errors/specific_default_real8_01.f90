program specific_default_real8_01
    implicit none
    real(4) :: x
    complex(4) :: c
    x = 1.0_4
    c = (3.0_4, 4.0_4)
    print *, alog(x)
    print *, alog10(x)
    print *, amax1(x, x)
    print *, amin1(x, x)
    print *, amod(x, x)
    print *, cabs(c)
    print *, csqrt(c)
    print *, ifix(x)
end program
