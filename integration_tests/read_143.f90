program read_143
    ! The sign and rounding modes in the format of a READ are not the start of
    ! another descriptor: SP is not S and 1P, RZ is not R and Z.
    implicit none
    character(len=20) :: s = '  12345.6 7'
    character(len=2), parameter :: modes(11) = &
        ['S ', 'SS', 'SP', 'RU', 'RD', 'RN', 'RZ', 'RC', 'RP', 'BN', 'sp']
    integer :: i, j, k, ios, u
    real(8) :: x, y

    do k = 1, size(modes)
        i = 0
        x = 0
        read(s, '(i4,'//trim(modes(k))//',f5.1)', iostat=ios) i, x
        if (ios /= 0) error stop 1
        if (i /= 12 .or. abs(x - 345.6_8) > 1.0e-9_8) error stop 2
        ! The mode ends directly before the next descriptor or group
        read(s, '('//trim(modes(k))//',i4,f5.1,'//trim(modes(k))//')') i, x
        if (i /= 12 .or. abs(x - 345.6_8) > 1.0e-9_8) error stop 3
        read(s, '(i4,'//trim(modes(k))//',2(f2.0))') i, x, y
        if (i /= 12 .or. abs(x - 34) > 1.0e-9_8 .or. abs(y - 5) > 1.0e-9_8) error stop 4
    end do

    ! A scale factor before the mode stays in effect
    read(s, '(i4,1p,sp,f5.1)') i, x
    if (abs(x - 34.56_8) > 1.0e-9_8) error stop 5
    read(s, '(i4,-1p,ss,f5.1,bn,i2)') i, x, j
    if (abs(x - 3456.0_8) > 1.0e-9_8 .or. j /= 7) error stop 6

    read(s, '(sp,bz,i5,ss,bn,i4)', iostat=ios) i, j
    if (ios == 0) error stop 7

    open(newunit=u, status='scratch', form='formatted')
    write(u, '(sp,i4,ss,f7.1)') 12, 345.6
    rewind(u)
    read(u, '(sp,i4,ss,f7.1)') i, x
    if (i /= 12 .or. abs(x - 345.6_8) > 1.0e-4_8) error stop 8
    close(u)

    print *, 'ok'
end program read_143
