program format_decimal_comma_01
    ! Decimal edit mode control descriptors DC and DP in FORMAT statements
    ! (F2018 13.2.1 / 13.8.8, #19351).
    implicit none
    character(len=50) :: s
    real :: x, y

    ! Lowercase dc in FORMAT statement
    write(s, 100) 1.5
    if (s /= " 1,50") error stop 1

    ! Issue #19351 pattern: dc with literal strings, F and I descriptors
    write(s, 110) 1.75, 1, 0.5
    if (s /= "   1,750   1   0,500") error stop 2

    ! Switching between default, dc, and dp within one FORMAT statement
    write(s, 120) 1.5, 2.5, 3.5
    if (s /= "  1.50   2,50   3.50") error stop 3

    ! Uppercase and mixed-case DC/DP
    write(s, 130) 1.25, 2.75
    if (s /= "  1,25   2.75") error stop 4

    write(s, 135) 1.25, 2.75
    if (s /= "  1,25   2.75") error stop 5

    ! Whitespace within DC/DP in FORMAT statement
    write(s, 140) 1.25, 2.75
    if (s /= "  1,25   2.75") error stop 6

    ! DC/DP alongside Dw.d double-precision data edit descriptor
    write(s, 150) 1.5d0, 2.5d0
    if (s /= "  0,1500D+01   0.2500D+01") error stop 7

    ! Standalone Dw.d with and without repeat count (must remain unaffected)
    write(s, 160) 1.5d0, 2.5d0, 3.5d0
    if (s /= "  0.1500D+01   0.2500D+01  0.3500D+01") error stop 8

    ! Formatted READ using DC/DP in a FORMAT statement
    s = "  1,50   2.50"
    read(s, 170) x, y
    if (abs(x - 1.5) > 1.0e-6 .or. abs(y - 2.5) > 1.0e-6) error stop 9

100 format (dc, f5.2)
110 format (dc, ' ', f7.3, ' ', i3, ' ', f7.3)
120 format (f6.2, 1x, dc, f6.2, 1x, dp, f6.2)
130 format (DC, F6.2, 1X, DP, F6.2)
135 format (Dc, F6.2, 1X, dP, F6.2)
140 format (d c, f6.2, 1x, d p, f6.2)
150 format (dc, d12.4, 1x, dp, d12.4)
160 format (d12.4, 1x, 2d12.4)
170 format (dc, f6.2, 1x, dp, f6.2)
end program format_decimal_comma_01
