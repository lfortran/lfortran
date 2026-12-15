program system_01
    ! A scalar reference to the GNU SYSTEM function that is broadcast to an
    ! array is evaluated once, not once per element.
    implicit none
    character(len=*), parameter :: fname = "system_01.tmp"
    integer :: rc(3), n, u, ios
    character(len=8) :: line

    open(newunit=u, file=fname, status="replace")
    close(u)
    rc = system("echo x >> " // fname)
    if (any(rc /= 0)) error stop 1

    n = 0
    open(newunit=u, file=fname, status="old")
    do
        read(u, '(a)', iostat=ios) line
        if (ios /= 0) exit
        n = n + 1
    end do
    close(u, status="delete")
    print *, n
    if (n /= 1) error stop 2
end program
