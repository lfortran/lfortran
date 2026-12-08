program format_128
    ! E, ES and D editing under RN round a tie to the even digit and under
    ! RC away from zero (#17052). The values are exact binary fractions.
    use, intrinsic :: iso_fortran_env, only: real128
    implicit none
    character(len=12) :: s
    real(4) :: x4
    real(real128) :: q, q_above

    write(s, '(rn,e10.2)') 0.125d0
    if (s /= '  0.12E+00') error stop 1
    write(s, '(rc,e10.2)') 0.125d0
    if (s /= '  0.13E+00') error stop 2
    write(s, '(rn,e10.2)') 0.375d0
    if (s /= '  0.38E+00') error stop 3
    write(s, '(rn,e10.1)') 0.25d0
    if (s /= '   0.2E+00') error stop 4
    write(s, '(rn,e10.1)') 0.75d0
    if (s /= '   0.8E+00') error stop 5

    write(s, '(rn,es10.2)') 1.125d0
    if (s /= '  1.12E+00') error stop 6
    write(s, '(rc,es10.2)') 1.125d0
    if (s /= '  1.13E+00') error stop 7
    write(s, '(rn,es10.2)') -1.125d0
    if (s /= ' -1.12E+00') error stop 8
    write(s, '(rc,es10.2)') -1.125d0
    if (s /= ' -1.13E+00') error stop 9

    write(s, '(rn,d10.2)') 0.125d0
    if (s /= '  0.12D+00') error stop 10
    write(s, '(rc,d10.2)') 0.125d0
    if (s /= '  0.13D+00') error stop 11

    x4 = 1.125
    write(s, '(rn,es10.2)') x4
    if (s /= '  1.12E+00') error stop 12
    write(s, '(rc,es10.2)') x4
    if (s /= '  1.13E+00') error stop 13

    q = 0.125_real128
    q_above = nearest(q, 1.0_real128)
    write(s, '(rn,e10.2)') q
    if (s /= '  0.12E+00') error stop 14
    write(s, '(rc,e10.2)') q
    if (s /= '  0.13E+00') error stop 15
    write(s, '(rn,e10.2)') q_above
    if (s /= '  0.13E+00') error stop 16

    print *, 'ok'
end program
