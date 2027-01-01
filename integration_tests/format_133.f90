program format_133
    ! The scale factor kP can have any number of digits.
    implicit none
    character(len=40) :: s
    real(8) :: x

    write(s, '(10PF20.2)') 4.6e-8_8
    if (s /= '              460.00') error stop 1
    write(s, '(11P,F20.2)') 4.6e-9_8
    if (s /= '              460.00') error stop 2
    write(s, '(+11PF20.2)') 4.6e-9_8
    if (s /= '              460.00') error stop 3
    write(s, '(-10PF20.12)') 4.6e9_8
    if (s /= '      0.460000000000') error stop 4
    write(s, '(010PF20.2)') 4.6e-8_8
    if (s /= '              460.00') error stop 5

    ! It has no effect on G editing with the F form of the value.
    write(s, '(11PG12.5)') 46.0_8
    if (s /= '  46.000') error stop 6
    write(s, '(1X,11PG12.5,A)') 46.0_8, '|'
    if (s /= '   46.000    |') error stop 7

    ! It holds until the next one, also in a group and after a repeat count.
    write(s, '(2(10PF8.1),0PF8.1)') 4.6e-9_8, 1.5e-8_8, 2.5_8
    if (s /= '    46.0   150.0     2.5') error stop 8
    write(s, '(10P2F8.1)') 4.6e-9_8, 1.5e-8_8
    if (s /= '    46.0   150.0') error stop 9
    write(s, '(1PE12.4,-1PE12.4)') 4.6_8, 4.6_8
    if (s /= '  4.6000E+00  0.0460E+02') error stop 10

    s = '46.0'
    read(s, '(10PF4.1)') x
    if (abs(x - 4.6e-9_8) > 1.0e-20_8) error stop 11

    print *, 'ok'
end program format_133
