program namelist_56
    ! Test reading multiple namelist groups from the same record in internal
    ! scalar strings, character arrays, and external files (#18738).
    implicit none

    integer :: a, b, c, ios, u, i
    real(8) :: rn_ediff, rn_ediss, rn_ebb
    logical :: ln_mxl0
    character(len=256) :: s
    character(len=40) :: arr(4)
    character(len=64) :: msg
    character(len=:), allocatable :: big_buf

    namelist /g/ a, msg
    namelist /h/ b
    namelist /k/ c
    namelist /namzdf/ a
    namelist /namzdf_ric/ c
    namelist /namzdf_tke/ rn_ediff, rn_ediss, rn_ebb, ln_mxl0

    ! 1. Directly adjacent groups after '/' in scalar internal string
    a = 0; b = 0
    s = '&g a=2 /&h b=3 /'
    read(s, nml=g, iostat=ios)
    if (ios /= 0 .or. a /= 2) error stop 1
    read(s, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 3) error stop 2

    ! 2. Space-separated and newline-separated groups in scalar internal string
    a = 0; b = 0; c = 0
    s = '&g a=10 / &h b=20 /' // new_line('a') // '&k c=30 /'
    read(s, nml=g, iostat=ios)
    if (ios /= 0 .or. a /= 10) error stop 3
    read(s, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 20) error stop 4
    read(s, nml=k, iostat=ios)
    if (ios /= 0 .or. c /= 30) error stop 5

    ! 3. Empty earlier group and empty target group, plus case-insensitive match
    b = 0
    s = '&G/&H b=17/'
    read(s, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 17) error stop 6

    b = 42
    s = '&g a=2 / &h/'
    read(s, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 42) error stop 7

    ! 4. Quoted strings containing '/' and doubled quotes inside earlier group
    a = 0; b = 0; msg = ''
    s = '&g msg="dir/sub ""a/b"" end" a=5 / &h b=6 /'
    read(s, nml=g, iostat=ios)
    if (ios /= 0 .or. a /= 5 .or. trim(msg) /= 'dir/sub "a/b" end') error stop 8
    read(s, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 6) error stop 9

    a = 0; b = 0; msg = ''
    s = "&g msg='it''s a/b/c' a=7 / &h b=8 /"
    read(s, nml=g, iostat=ios)
    if (ios /= 0 .or. a /= 7 .or. trim(msg) /= "it's a/b/c") error stop 10
    read(s, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 8) error stop 11

    ! 5. Prefix disambiguation and case-insensitive group name matching
    a = 0; c = 0
    rn_ediff = 0.0d0; rn_ediss = 0.0d0; rn_ebb = 0.0d0; ln_mxl0 = .false.
    s = '&namzdf_ric c=9 / &NamZdf_Tke rn_ediff=0.1d0, rn_ediss=0.7d0, ' // &
        'rn_ebb=67.83d0, ln_mxl0=.true. / &namzdf a=11 /'
    read(s, nml=namzdf, iostat=ios)
    if (ios /= 0 .or. a /= 11) error stop 12
    read(s, nml=namzdf_tke, iostat=ios)
    if (ios /= 0) error stop 13
    if (abs(rn_ediff - 0.1d0) > 1.0d-12) error stop 14
    if (abs(rn_ediss - 0.7d0) > 1.0d-12) error stop 15
    if (abs(rn_ebb - 67.83d0) > 1.0d-12) error stop 16
    if (.not. ln_mxl0) error stop 17

    ! Reverse order: shorter prefix first, longer group second
    rn_ediff = 0.0d0; ln_mxl0 = .false.
    s = '&namzdf a=12 / &namzdf_ric c=13 / &namzdf_tke rn_ediff=0.25d0, ln_mxl0=.true. /'
    read(s, nml=namzdf_tke, iostat=ios)
    if (ios /= 0 .or. abs(rn_ediff - 0.25d0) > 1.0d-12 .or. .not. ln_mxl0) error stop 18

    ! 6. Legacy &end and $group ... $end forms
    a = 0; b = 0
    s = '&g a=21 &end &h b=22 &end'
    read(s, nml=g, iostat=ios)
    if (ios /= 0 .or. a /= 21) error stop 19
    read(s, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 22) error stop 20

    a = 0; b = 0
    s = '$g a=23 $end $h b=24 $end'
    read(s, nml=g, iostat=ios)
    if (ios /= 0 .or. a /= 23) error stop 21
    read(s, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 24) error stop 22

    ! 7. Character array internal file: groups sharing and spanning records
    a = 0; b = 0; c = 0
    arr(1) = '! &h b=99 /'
    arr(2) = '&g a=31 ! / &h b=88 /'
    arr(3) = '/ &h'
    arr(4) = 'b=32 / &k c=33 /'
    read(arr, nml=g, iostat=ios)
    if (ios /= 0 .or. a /= 31) error stop 23
    read(arr, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 32) error stop 24
    read(arr, nml=k, iostat=ios)
    if (ios /= 0 .or. c /= 33) error stop 25

    ! 8. External file with multiple groups on the same line and missing group
    open(newunit=u, status='scratch')
    write(u, '(A)') "! comment with &h b=99 /"
    write(u, '(A)') "&g a=41 / &h b=42 /"
    rewind(u)
    b = 0
    read(u, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 42) error stop 26
    rewind(u)
    c = 99
    read(u, nml=k, iostat=ios)
    if (ios >= 0 .or. c /= 99) error stop 27
    close(u)

    ! 9. NEMO-style concatenated allocatable buffer with many groups on one line
    big_buf = ''
    do i = 1, 60
        big_buf = big_buf // '&namdummy a=1, msg="path/to/file" / '
    end do
    big_buf = big_buf // '&namzdf a=0 / &namzdf_ric c=0 / ' // &
              '&namzdf_tke rn_ediff=0.1d0, rn_ediss=0.7d0, rn_ebb=67.83d0, ln_mxl0=.true. / ' // &
              '&namzdf_gls a=2 /'
    rn_ediff = 0.0d0; rn_ediss = 0.0d0; rn_ebb = 0.0d0; ln_mxl0 = .false.
    read(big_buf, nml=namzdf_tke, iostat=ios)
    if (ios /= 0) error stop 28
    if (abs(rn_ediff - 0.1d0) > 1.0d-12) error stop 29
    if (abs(rn_ediss - 0.7d0) > 1.0d-12) error stop 30
    if (abs(rn_ebb - 67.83d0) > 1.0d-12) error stop 31
    if (.not. ln_mxl0) error stop 32

    print *, "ok"
end program namelist_56
