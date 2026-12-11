program format_129
    ! F, EN, G and ES editing round the exact decimal value of the binary
    ! number under the rounding mode (#17052).
    use, intrinsic :: iso_fortran_env, only: real128
    implicit none
    real(8), parameter :: x(4) = [0.546875d0, 0.765625d0, 0.296875d0, 0.921875d0]
    character(len=40) :: s
    real(4) :: x4

    ! Exactly representable values print their exact digits
    write(s, '(rn,f20.18)') 2.5d0
    if (s /= '2.500000000000000000') error stop 1
    write(s, '(rn,f25.20)') 0.1d0
    if (s /= '   0.10000000000000000555') error stop 2
    x4 = 0.1
    write(s, '(rn,f20.15)') x4
    if (s /= '   0.100000001490116') error stop 3

    ! Ties: RN to even, RC away from zero
    write(s, '(rn,4f9.5)') x
    if (s /= '  0.54688  0.76562  0.29688  0.92188') error stop 4
    write(s, '(rc,4f9.5)') x
    if (s /= '  0.54688  0.76563  0.29688  0.92188') error stop 5
    write(s, '(rn,f4.1)') 0.25d0
    if (s /= ' 0.2') error stop 6
    write(s, '(rn,f4.1)') -0.25d0
    if (s /= '-0.2') error stop 7
    write(s, '(rc,f4.1)') -0.25d0
    if (s /= '-0.3') error stop 8
    write(s, '(rn,f5.2)') 0.125d0
    if (s /= ' 0.12') error stop 9
    write(s, '(rn,f4.0)') 2.5d0
    if (s /= '  2.') error stop 10
    write(s, '(rc,f4.0)') 2.5d0
    if (s /= '  3.') error stop 11
    write(s, '(rn,1p,f12.4)') 0.0546875d0
    if (s /= '      0.5469') error stop 12

    ! Values just below or above a tie, and directed rounding
    write(s, '(rn,f4.2)') 2.675d0
    if (s /= '2.67') error stop 13
    write(s, '(ru,f5.2)') 0.1d0
    if (s /= ' 0.11') error stop 14
    write(s, '(rd,f5.2)') 0.3d0
    if (s /= ' 0.29') error stop 15
    write(s, '(rz,f5.2)') -0.3d0
    if (s /= '-0.29') error stop 16
    write(s, '(rd,f6.2)') -0.1d0
    if (s /= ' -0.11') error stop 17
    write(s, '(ru,f6.2)') -0.1d0
    if (s /= ' -0.10') error stop 18

    ! Carries
    write(s, '(rn,f5.2)') 9.995d0
    if (s /= ' 9.99') error stop 19
    write(s, '(ru,f5.2)') 9.995d0
    if (s /= '10.00') error stop 20
    write(s, '(ru,f4.2)') 9.995d0
    if (s /= '****') error stop 21

    ! EN
    write(s, '(ru,en12.2)') 0.1d0
    if (s /= '  100.01E-03') error stop 22
    write(s, '(rn,en12.2)') 0.765625d0
    if (s /= '  765.62E-03') error stop 23
    write(s, '(rc,en12.2)') 0.765625d0
    if (s /= '  765.63E-03') error stop 24
    write(s, '(rn,en10.2)') 999.996d0
    if (s /= '  1.00E+03') error stop 25

    ! EN0.0E0 rounding, negative values and carries
    write(s, '(rn,en0.0e0)') 0.0d0
    if (s /= '0.E+0') error stop 34
    write(s, '(rn,en0.0e0)') 2.5d0
    if (s /= '2.E+0') error stop 35
    write(s, '(rc,en0.0e0)') 2.5d0
    if (s /= '3.E+0') error stop 36
    write(s, '(ru,en0.0e0)') 1.1d0
    if (s /= '2.E+0') error stop 37
    write(s, '(rd,en0.0e0)') 1.9d0
    if (s /= '1.E+0') error stop 38
    write(s, '(rz,en0.0e0)') 1.9d0
    if (s /= '1.E+0') error stop 39
    write(s, '(rd,en0.0e0)') -1.1d0
    if (s /= '-2.E+0') error stop 40
    write(s, '(ru,en0.0e0)') -1.1d0
    if (s /= '-1.E+0') error stop 41
    write(s, '(ru,en0.0e0)') 9.9d0
    if (s /= '10.E+0') error stop 42
    write(s, '(rc,en0.0e0)') 999.5d0
    if (s /= '1.E+3') error stop 43
    write(s, '(ru,en0.0e0)') 999.5d0
    if (s /= '1.E+3') error stop 44
    write(s, '(rd,en0.0e0)') -999.5d0
    if (s /= '-1.E+3') error stop 45
    write(s, '(ru,en0.0e0)') -999.5d0
    if (s /= '-999.E+0') error stop 46

    ! real(16) EN rounding and carries
    write(s, '(rn,en12.2)') 0.765625_real128
    if (s /= '  765.62E-03') error stop 47
    write(s, '(rc,en12.2)') 0.765625_real128
    if (s /= '  765.63E-03') error stop 48
    write(s, '(ru,en12.2)') 9.991_real128
    if (s /= '   10.00E+00') error stop 49
    write(s, '(ru,en12.2)') 999.991_real128
    if (s /= '    1.00E+03') error stop 50

    ! G
    write(s, '(rn,g10.2)') 0.125d0
    if (s /= '  0.12    ') error stop 26
    write(s, '(ru,g10.2)') 0.125d0
    if (s /= '  0.13    ') error stop 27
    write(s, '(rd,g10.2)') 1.125d0
    if (s /= '   1.1    ') error stop 28

    ! ES
    write(s, '(rn,es9.0)') 2.5d0
    if (s /= '   2.E+00') error stop 29
    write(s, '(rc,es9.0)') 2.5d0
    if (s /= '   3.E+00') error stop 30
    write(s, '(ru,es9.0)') 2.1d0
    if (s /= '   3.E+00') error stop 31
    write(s, '(rn,es8.1)') 9.96d99
    if (s /= ' 1.0+100') error stop 32
    write(s, '(ru,es8.1)') 9.95d-100
    if (s /= ' 1.0E-99') error stop 33

    print *, 'ok'
end program
