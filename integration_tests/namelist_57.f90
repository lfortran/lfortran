program namelist_57
    ! Edge cases for namelist group scanning (#18738):
    ! - quoted strings in earlier groups containing '&h', '&end', '$end', '/', '!'
    ! - multi-line quoted strings spanning records in character arrays
    ! - '$' in identifier disambiguation and bare '$' legacy group terminator
    ! - missing group in internal scalar and character array files returning EOF
    implicit none

    integer :: a, b, ios
    character(len=256) :: s
    character(len=40) :: arr(4)
    character(len=64) :: msg

    namelist /g/ a, msg
    namelist /h/ b

    ! 1. Double-quoted string containing '&h b=99 /' inside earlier group
    b = 0
    s = '&g msg="&h b=99 /" a=2 / &h b=3 /'
    read(s, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 3) error stop 1

    ! 2. Doubled double quotes inside earlier group
    b = 0
    s = '&g msg="hi ""&h b=99 /"" ok" a=2 / &h b=4 /'
    read(s, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 4) error stop 2

    ! 3. Single-quoted string with doubled single quotes containing '&h b=99 /'
    b = 0
    s = "&g msg='it''s &h b=99 /' a=2 / &h b=5 /"
    read(s, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 5) error stop 3

    ! 4. '!' and '&end' inside quoted string must not comment out or terminate &g
    b = 0
    s = '&g msg="a ! &end &h b=99 /" / &h b=6 /'
    read(s, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 6) error stop 4

    ! 5. Quote-only string '""""' followed immediately by group terminator
    b = 0
    s = '&g msg="""" / &h b=7 /'
    read(s, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 7) error stop 5

    ! 6. Multi-line quoted string in character array containing '&h b=99 /'
    b = 0
    arr(1) = '&g msg="line1'
    arr(2) = '&h b=99 /'
    arr(3) = 'line3" / &h b=8 /'
    arr(4) = ''
    read(arr, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 8) error stop 6

    ! 7. '$' as identifier char in '&h$1' must not match '&h'
    b = 0
    s = '&h$1 b=99 / &h b=9 /'
    read(s, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 9) error stop 7

    ! 8. Legacy bare '$' terminator and quoted '$end $h' inside skipped '$g'
    a = 0; b = 0
    s = '$g msg="$end $h b=99 $" a=10 $ $h b=11 $'
    read(s, nml=g, iostat=ios)
    if (ios /= 0 .or. a /= 10) error stop 8
    read(s, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 11) error stop 9

    ! 9. Space between '&' and group name must not match
    b = 77
    s = '& h b=12 /'
    read(s, nml=h, iostat=ios)
    if (ios >= 0 .or. b /= 77) error stop 10

    ! 10. Missing group in scalar internal string returns EOF (iostat < 0)
    b = 88
    s = '&g a=2 / &other x=3 /'
    read(s, nml=h, iostat=ios)
    if (ios >= 0 .or. b /= 88) error stop 11

    ! 11. Missing group in character array internal file returns EOF (iostat < 0)
    b = 99
    arr(1) = '&g a=2 /'
    arr(2) = '! &h b=12 /'
    arr(3) = ''
    arr(4) = ''
    read(arr, nml=h, iostat=ios)
    if (ios >= 0 .or. b /= 99) error stop 12

    print *, "ok"
end program namelist_57
