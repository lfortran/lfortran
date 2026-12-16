program read_internal_end_01
    implicit none
    character(len=32) :: blank_str, bad_str, partial_str
    real(8) :: r8
    real(4) :: r4
    integer :: i4, j4, ios
    logical :: lg

    blank_str = ''
    bad_str = 'not_a_number'
    partial_str = '12   '

    ! Blank string -> END=, not ERR= (real(8))
    r8 = 0.0d0
    read(blank_str, *, err=901, end=101) r8
    error stop 1
101 continue

    ! Blank string -> END=, not ERR= (integer)
    i4 = 0
    read(blank_str, *, err=902, end=102) i4
    error stop 2
102 continue

    ! Blank string -> END=, not ERR= (real(4))
    r4 = 0.0
    read(blank_str, *, err=903, end=103) r4
    error stop 3
103 continue

    ! Blank string -> END=, not ERR= (logical)
    lg = .false.
    read(blank_str, *, err=904, end=104) lg
    error stop 4
104 continue

    ! Partial string: 1st item read, 2nd hits blank -> END=
    i4 = 0
    j4 = 0
    read(partial_str, *, err=905, end=105) i4, j4
    error stop 5
105 continue
    if (i4 /= 12) error stop 6

    ! Invalid non-blank string -> ERR=, not END=
    read(bad_str, *, err=106, end=906) r8
    error stop 7
106 continue

    ! IOSTAT < 0 on blank string
    read(blank_str, *, iostat=ios) r8
    if (ios >= 0) error stop 8

    ! IOSTAT > 0 on invalid string
    read(bad_str, *, iostat=ios) r8
    if (ios <= 0) error stop 9

    print *, "ok"
    stop

901 error stop 11
902 error stop 12
903 error stop 13
904 error stop 14
905 error stop 15
906 error stop 16
end program
