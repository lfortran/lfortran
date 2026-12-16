program namelist_50
    implicit none
    integer :: u, ierr
    integer :: x = 7
    logical :: a = .false.
    namelist /present_nml/ x
    namelist /missing_nml/ a

    open(newunit=u, status="scratch")
    write(u, '(A)') "&present_nml"
    write(u, '(A)') "  x = 42"
    write(u, '(A)') "/"
    rewind(u)

    read(u, nml=missing_nml, iostat=ierr)
    if (ierr >= 0) error stop 1
    if (a .neqv. .false.) error stop 2

    rewind(u)
    read(u, nml=missing_nml, end=100, err=200)
    error stop 3
100 continue

    rewind(u)
    read(u, nml=present_nml, iostat=ierr)
    if (ierr /= 0) error stop 4
    if (x /= 42) error stop 5

    close(u)
    print *, "ok"
    stop
200 error stop 6
end program
