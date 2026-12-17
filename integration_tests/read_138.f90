program read_138
    ! READ with a scalar integer POINTER or ALLOCATABLE variable as the
    ! unit (#20932)
    implicit none
    integer, target :: u
    integer, pointer :: p
    integer, allocatable :: a
    integer :: x, y, ios

    u = 10
    p => u
    open (u, status='scratch')
    write (p, *) 42
    write (p, *) 43, 44
    write (p, *) 45
    rewind (p)
    read (p, *) x
    if (x /= 42) error stop
    read (p, *, iostat=ios) x, y
    if (ios /= 0) error stop
    if (x /= 43 .or. y /= 44) error stop
    read (p, *)
    read (p, *, iostat=ios)
    if (ios >= 0) error stop
    close (p)

    allocate (a, source=11)
    open (a, status='scratch')
    write (a, '(i0)') 7
    write (a, '(i0)') 8
    rewind (a)
    read (a, '(i3)') x
    if (x /= 7) error stop
    read (a, *) x
    if (x /= 8) error stop
    close (a)

    print '(a)', 'ok'
end program read_138
