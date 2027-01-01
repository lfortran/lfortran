program namelist_52
    ! Namelist READ of quoted strings longer than 255 characters
    implicit none
    character(len=1024) :: s_long, expected_long
    character(len=512) :: s_pad
    character(len=20) :: s_short
    character(len=600) :: arr(2), expected_arr
    character(len=1200) :: internal_buf
    integer :: after_val, ios, u
    character(len=256) :: msg
    namelist /base_mesh/ s_pad, s_long, s_short, arr, after_val

    ! 1. Padded >255-char single-quoted string + next-line variable
    s_pad = ''
    s_long = ''
    s_short = ''
    arr = ''
    after_val = 0
    open(newunit=u, status='scratch')
    write(u, '(a)') "&base_mesh"
    write(u, '(a)') "s_pad = '" // "data/mesh_C16" // repeat(' ', 500) // "'"
    write(u, '(a)') "after_val = 42"
    write(u, '(a)') "/"
    rewind(u)
    ios = 0
    msg = ''
    read(u, nml=base_mesh, iostat=ios, iomsg=msg)
    close(u)
    if (ios /= 0) error stop 1
    if (trim(s_pad) /= "data/mesh_C16") error stop 2
    if (after_val /= 42) error stop 3

    ! 2. Non-space characters and doubled single-quote escape past byte 255,
    !    plus truncation into a shorter character(len=20) variable
    expected_long = repeat('a', 300) // "it's_past_255_" // repeat('b', 400) // "_tail"
    s_long = ''
    s_short = ''
    after_val = 0
    open(newunit=u, status='scratch')
    write(u, '(a)') "&base_mesh"
    write(u, '(a)') "s_long = '" // repeat('a', 300) // "it''s_past_255_" // &
                    repeat('b', 400) // "_tail'"
    write(u, '(a)') "s_short = '" // "0123456789abcdefghij" // repeat('z', 300) // "'"
    write(u, '(a)') "after_val = 99"
    write(u, '(a)') "/"
    rewind(u)
    ios = 0
    msg = ''
    read(u, nml=base_mesh, iostat=ios, iomsg=msg)
    close(u)
    if (ios /= 0) error stop 4
    if (s_long /= expected_long) error stop 5
    if (s_short /= "0123456789abcdefghij") error stop 6
    if (after_val /= 99) error stop 7

    ! 3. Double-quoted long string with doubled "" escape past byte 255
    expected_long = repeat('x', 280) // 'say "hi" here' // repeat('y', 350) // "END"
    s_long = ''
    after_val = 0
    open(newunit=u, status='scratch')
    write(u, '(a)') '&base_mesh'
    write(u, '(a)') 's_long = "' // repeat('x', 280) // 'say ""hi"" here' // &
                    repeat('y', 350) // 'END"'
    write(u, '(a)') 'after_val = 77'
    write(u, '(a)') '/'
    rewind(u)
    ios = 0
    msg = ''
    read(u, nml=base_mesh, iostat=ios, iomsg=msg)
    close(u)
    if (ios /= 0) error stop 8
    if (s_long /= expected_long) error stop 9
    if (after_val /= 77) error stop 10

    ! 4. Repeat count with a >255-char quoted string
    expected_arr = repeat('m', 300) // "_mid_" // repeat('n', 200)
    arr = ''
    after_val = 0
    open(newunit=u, status='scratch')
    write(u, '(a)') "&base_mesh"
    write(u, '(a)') "arr = 2*'" // trim(expected_arr) // "'"
    write(u, '(a)') "after_val = 123"
    write(u, '(a)') "/"
    rewind(u)
    ios = 0
    msg = ''
    read(u, nml=base_mesh, iostat=ios, iomsg=msg)
    close(u)
    if (ios /= 0) error stop 11
    if (arr(1) /= expected_arr .or. arr(2) /= expected_arr) error stop 12
    if (after_val /= 123) error stop 13

    ! 5. Internal file read with >255-char quoted string and comma separator
    expected_long = repeat('p', 400) // "_internal_" // repeat('q', 200)
    s_long = ''
    after_val = 0
    internal_buf = "&base_mesh s_long = '" // trim(expected_long) // "', after_val = 55 /"
    ios = 0
    msg = ''
    read(internal_buf, nml=base_mesh, iostat=ios, iomsg=msg)
    if (ios /= 0) error stop 14
    if (s_long /= expected_long) error stop 15
    if (after_val /= 55) error stop 16

    ! 6. Namelist write/read round-trip of a >255-char string
    expected_long = repeat('r', 350) // "don't_truncate_" // repeat('s', 350)
    s_long = expected_long
    s_pad = "roundtrip_value"
    after_val = 88
    open(newunit=u, status='scratch', delim='apostrophe')
    write(u, nml=base_mesh)
    rewind(u)
    s_long = ''
    s_pad = ''
    after_val = 0
    read(u, nml=base_mesh, iostat=ios, iomsg=msg)
    close(u)
    if (ios /= 0) error stop 17
    if (s_long /= expected_long) error stop 18
    if (trim(s_pad) /= "roundtrip_value") error stop 19
    if (after_val /= 88) error stop 20

    ! 7. Quoted strings that look like repeat counts or namelist delimiters
    s_short = ''
    s_pad = ''
    after_val = 0
    open(newunit=u, status='scratch')
    write(u, '(a)') "&base_mesh"
    write(u, '(a)') "s_short = '2*abc', s_pad = '/', after_val = 11"
    write(u, '(a)') "/"
    rewind(u)
    ios = 0
    msg = ''
    read(u, nml=base_mesh, iostat=ios, iomsg=msg)
    close(u)
    if (ios /= 0) error stop 21
    if (trim(s_short) /= "2*abc") error stop 22
    if (trim(s_pad) /= "/") error stop 23
    if (after_val /= 11) error stop 24

    print *, "ok"
end program namelist_52
