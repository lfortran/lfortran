program format_130
    ! Zero-width F0.d editing omits the leading zero for positive and negative
    ! zero (and values rounding to zero) when d > 0, while preserving a digit
    ! when d == 0 (#18351, #18604, #18940).
    use, intrinsic :: iso_fortran_env, only: real128
    implicit none
    character(len=120) :: s
    real(4) :: z4, nz4, sm4, nsm4
    real(8) :: z8, nz8, sm8, nsm8
    real(real128) :: z16, nz16

    z4 = 0.0
    nz4 = -0.0
    sm4 = 0.0001
    nsm4 = -0.0001

    z8 = 0.0d0
    nz8 = -0.0d0
    sm8 = 0.0001d0
    nsm8 = -0.0001d0

    z16 = 0.0_real128
    nz16 = -0.0_real128

    ! Zero-width F0.d with d > 0 on positive and negative zero (real(4))
    write(s, '(f0.1)') z4
    if (s /= '.0') error stop 1
    write(s, '(f0.1)') nz4
    if (s /= '-.0') error stop 2
    write(s, '(f0.3)') z4
    if (s /= '.000') error stop 3
    write(s, '(f0.3)') nz4
    if (s /= '-.000') error stop 4
    write(s, '(f0.3)') 0.5
    if (s /= '.500') error stop 5
    write(s, '(f0.3)') -0.5
    if (s /= '-.500') error stop 6
    write(s, '(f0.2)') -0.25
    if (s /= '-.25') error stop 7
    write(s, '(f6.3)') -0.25
    if (s /= '-0.250') error stop 8

    ! Values rounding to zero and rounding up to 1.0
    write(s, '(f0.1)') sm4
    if (s /= '.0') error stop 9
    write(s, '(f0.1)') nsm4
    if (s /= '-.0') error stop 10
    write(s, '(f0.3)') sm4
    if (s /= '.000') error stop 11
    write(s, '(f0.3)') nsm4
    if (s /= '-.000') error stop 12
    write(s, '(f0.1)') 0.99
    if (s /= '1.0') error stop 13

    ! Zero-width F0.d with d > 0 on real(8) and concatenated formats
    write(s, '(A,I3.3,f0.8,A)') 'part', 0, z8, '.h5'
    if (s /= 'part000.00000000.h5') error stop 14
    write(s, '(A,I3.3,f0.8,A)') 'part', 1, 0.1d0, '.h5'
    if (s /= 'part001.10000000.h5') error stop 15
    write(s, '(f0.8)') nz8
    if (s /= '-.00000000') error stop 16
    write(s, '(f0.3)') sm8
    if (s /= '.000') error stop 17
    write(s, '(f0.3)') nsm8
    if (s /= '-.000') error stop 18
    write(s, '(I2.2,f0.3)') 0, z8
    if (s /= '00.000') error stop 19

    ! F0.0 must keep the leading zero so at least one digit is emitted
    write(s, '(f0.0)') z4
    if (s /= '0.') error stop 20
    write(s, '(f0.0)') nz4
    if (s /= '-0.') error stop 21
    write(s, '(f0.0)') sm4
    if (s /= '0.') error stop 22
    write(s, '(f0.0)') nsm4
    if (s /= '-0.') error stop 23
    write(s, '(f0.0)') z8
    if (s /= '0.') error stop 24
    write(s, '(f0.0)') nz8
    if (s /= '-0.') error stop 25

    ! Sign controls, scale factors, and directed rounding with F0.d
    write(s, '(sp,f0.1)') z4
    if (s /= '+.0') error stop 26
    write(s, '(sp,f0.1)') nz4
    if (s /= '-.0') error stop 27
    write(s, '(sp,f0.0)') z4
    if (s /= '+0.') error stop 28
    write(s, '(sp,f0.0)') nz4
    if (s /= '-0.') error stop 29
    write(s, '(1p,f0.1)') z4
    if (s /= '.0') error stop 30
    write(s, '(-1p,f0.1)') 0.4
    if (s /= '.0') error stop 31
    write(s, '(rd,f0.1)') sm4
    if (s /= '.0') error stop 32
    write(s, '(ru,f0.1)') nsm4
    if (s /= '-.0') error stop 33

    ! Multi-digit zero width (F00.3) vs leading-zero positive width (F03.1)
    write(s, '(f00.3)') z4
    if (s /= '.000') error stop 34
    write(s, '(f03.1)') z4
    if (s /= '0.0') error stop 35
    write(s, '(f03.1)') 0.5
    if (s /= '0.5') error stop 36
    write(s, '(ss,f03.1)') 0.5
    if (s /= '0.5') error stop 37

    ! Fixed-width fields: d == 0 must not drop the only digit; d > 0 may drop
    write(s, '(f1.0)') z4
    if (s /= '*') error stop 38
    write(s, '(f2.0)') z4
    if (s /= '0.') error stop 39
    write(s, '(f2.0)') nz4
    if (s /= '**') error stop 40
    write(s, '(ss,f1.0)') z4
    if (s /= '*') error stop 41
    write(s, '(ss,f2.0)') nz4
    if (s /= '**') error stop 42
    write(s, '(f2.1)') z4
    if (s /= '.0') error stop 43
    write(s, '(f2.1)') nz4
    if (s /= '**') error stop 44
    write(s, '(f3.1)') z4
    if (s /= '0.0') error stop 45
    write(s, '(f3.1)') nz4
    if (s /= '-.0') error stop 46

    ! real(16) consistency
    write(s, '(f0.3)') z16
    if (s /= '.000') error stop 47
    write(s, '(f0.3)') nz16
    if (s /= '-.000') error stop 48
    write(s, '(f0.0)') z16
    if (s /= '0.') error stop 49
    write(s, '(f0.0)') nz16
    if (s /= '-0.') error stop 50
    write(s, '(f1.0)') z16
    if (s /= '*') error stop 51
    write(s, '(f2.0)') nz16
    if (s /= '**') error stop 52
end program
