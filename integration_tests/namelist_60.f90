program namelist_60
    ! Free text between namelist groups. A '$' or '&' inside the text, such as
    ! "m$s" or "AT&T", does not start a namelist group, so the groups that
    ! follow the text are still found.
    implicit none

    integer :: a, b, c, ios, u
    character(len=80) :: arr(7)

    namelist /g/ a
    namelist /h/ b
    namelist /k/ c

    ! 1. External file, text with an odd number of '$' and an apostrophe
    open(newunit=u, status='scratch', action='readwrite')
    write(u, '(a)') 'c The g namelist: sound speed (m$s; default = 50.)'
    write(u, '(a)') ' &g'
    write(u, '(a)') '   a = 1,'
    write(u, '(a)') ' /'
    write(u, '(a)') "c diffusion (m^2$s), don't use $x here"
    write(u, '(a)') 'c   * 50 m$s is unrealistic'
    write(u, '(a)') ''
    write(u, '(a)') '&h'
    write(u, '(a)') '   b = 2,'
    write(u, '(a)') ' /'
    write(u, '(a)') 'c AT&T, x&y'
    write(u, '(a)') ' &k c = 3 /'
    rewind(u)
    a = 0; b = 0; c = 0
    read(u, nml=g, iostat=ios)
    if (ios /= 0 .or. a /= 1) error stop 1
    read(u, nml=k, iostat=ios)
    if (ios /= 0 .or. c /= 3) error stop 2

    ! 2. Text after the end of a group in the same record
    rewind(u)
    write(u, '(a)') '&g a = 4 / speed in m$s'
    write(u, '(a)') '&h b = 5 / R&D'
    write(u, '(a)') '&k c = 6 /'
    rewind(u)
    read(u, nml=k, iostat=ios)
    if (ios /= 0 .or. c /= 6) error stop 3
    rewind(u)
    read(u, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 5) error stop 4
    close(u)

    ! 3. Internal file
    arr(1) = 'cost in US$x'
    arr(2) = '  &g a = 7'
    arr(3) = '  /'
    arr(4) = 'frequency (1$s; default = 0.01)'
    arr(5) = '&h b = 8 / &k c = 9 /'
    arr(6) = ''
    arr(7) = ''
    read(arr, nml=g, iostat=ios)
    if (ios /= 0 .or. a /= 7) error stop 5
    read(arr, nml=h, iostat=ios)
    if (ios /= 0 .or. b /= 8) error stop 6
    read(arr, nml=k, iostat=ios)
    if (ios /= 0 .or. c /= 9) error stop 7

    print *, "ok"
end program namelist_60
