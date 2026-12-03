program format_124
    ! E, ES and D editing round the exact value of a real to the shown digits,
    ! honoring the rounding mode, for every number of digits d (#19665)
    implicit none
    integer, parameter :: dp = kind(1.0d0)
    character(len=26) :: s

    ! d = 15 rounds instead of truncating the digit string
    write(s, '(E23.15)') 1.2345678_dp
    if (s /= '  0.123456780000000E+01') error stop 1
    write(s, '(RN,E23.15)') 1.2345678_dp
    if (s /= '  0.123456780000000E+01') error stop 2
    write(s, '(RC,E23.15)') 1.2345678_dp
    if (s /= '  0.123456780000000E+01') error stop 3
    write(s, '(E23.15)', round='nearest') 1.2345678_dp
    if (s /= '  0.123456780000000E+01') error stop 4
    write(s, '(RU,E23.15)') 1.2345678_dp
    if (s /= '  0.123456780000000E+01') error stop 5
    write(s, '(RD,E23.15)') 1.2345678_dp
    if (s /= '  0.123456779999999E+01') error stop 6
    write(s, '(RD,E23.15)') -1.2345678_dp
    if (s /= ' -0.123456780000000E+01') error stop 7
    write(s, '(E23.15E3)') 6748333037.104149818_dp
    if (s /= ' 0.674833303710415E+010') error stop 8
    write(s, '(E23.15)') 2.0_dp/3.0_dp
    if (s /= '  0.666666666666667E+00') error stop 9
    write(s, '(E23.15)') -1.0_dp/7.0_dp
    if (s /= ' -0.142857142857143E+00') error stop 10
    write(s, '(ES22.14)') 2.0_dp/3.0_dp
    if (s /= '  6.66666666666667E-01') error stop 11
    write(s, '(D23.15)') 2.0_dp/3.0_dp
    if (s /= '  0.666666666666667D+00') error stop 12

    ! RU and RD see the digits beyond the 15th
    write(s, '(RU,E17.10)') 0.1_dp
    if (s /= ' 0.1000000001E+00') error stop 13
    write(s, '(RD,E17.10)') 0.1_dp
    if (s /= ' 0.1000000000E+00') error stop 14
    write(s, '(RU,E17.10)') -0.1_dp
    if (s /= '-0.1000000000E+00') error stop 15
    write(s, '(RD,E17.10)') -0.1_dp
    if (s /= '-0.1000000001E+00') error stop 16
    write(s, '(RU,ES17.10)') 0.1_dp
    if (s /= ' 1.0000000001E-01') error stop 17

    ! A rounding carry with a negative scale factor
    write(s, '(-1P,E12.4)') 0.99999_dp
    if (s /= '  0.0100E+02') error stop 18
    write(s, '(-1P,E12.4)') 0.099999_dp
    if (s /= '  0.0100E+01') error stop 19

    ! Default rounding at several d
    write(s, '(E20.12)') 1.2345678_dp
    if (s /= '  0.123456780000E+01') error stop 20
    write(s, '(E22.14)') 1.2345678_dp
    if (s /= '  0.12345678000000E+01') error stop 21
    write(s, '(E24.16)') 1.2345678_dp
    if (s /= '  0.1234567800000000E+01') error stop 22
    write(s, '(E25.17)') 1.2345678_dp
    if (s /= '  0.12345678000000000E+01') error stop 23
    write(s, '(E20.12)') 2.0_dp/3.0_dp
    if (s /= '  0.666666666667E+00') error stop 24
    write(s, '(E21.13)') 2.0_dp/3.0_dp
    if (s /= '  0.6666666666667E+00') error stop 25
    write(s, '(E22.14)') 2.0_dp/3.0_dp
    if (s /= '  0.66666666666667E+00') error stop 26
    write(s, '(E24.16)') 2.0_dp/3.0_dp
    if (s /= '  0.6666666666666666E+00') error stop 27
    write(s, '(E25.17)') 2.0_dp/3.0_dp
    if (s /= '  0.66666666666666663E+00') error stop 28
    write(s, '(E22.14)') -1.0_dp/7.0_dp
    if (s /= ' -0.14285714285714E+00') error stop 29
    write(s, '(E24.16)') -1.0_dp/7.0_dp
    if (s /= ' -0.1428571428571428E+00') error stop 30
    write(s, '(E25.17)') -1.0_dp/7.0_dp
    if (s /= ' -0.14285714285714285E+00') error stop 31
    write(s, '(E23.15)') 123456.789_dp
    if (s /= '  0.123456789000000E+06') error stop 32

    print *, 'PASS'
end program
