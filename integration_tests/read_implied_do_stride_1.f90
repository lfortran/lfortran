program read_implied_do_stride_1
    ! READ of an implied DO with runtime bounds and a non-unit or negative
    ! increment over array elements (#17309)
    implicit none
    integer :: u, n, i, inc, z, a(4)
    integer, allocatable :: b(:)
    character(len=32) :: s

    n = 4
    inc = 2

    ! Formatted (list-directed) external file
    open(newunit=u, status='scratch')
    write(u, *) 10, 30
    write(u, *) 40, 30, 20, 10
    write(u, *) 10, 30
    rewind(u)
    a = 0
    read(u, *) (a(i), i=1, n, 2)
    print *, a
    if (any(a /= [10, 0, 30, 0])) error stop 1
    a = 0
    read(u, *) (a(i), i=n, 1, -1)
    print *, a
    if (any(a /= [10, 20, 30, 40])) error stop 2
    a = 0
    read(u, *) (a(i), i=2, n, inc)
    print *, a
    if (any(a /= [0, 10, 0, 30])) error stop 3
    close(u)

    ! Zero-trip loops followed by another item
    z = n - 4
    open(newunit=u, status='scratch')
    write(u, *) 7
    write(u, *) 8
    rewind(u)
    a = 0
    read(u, *) (a(i), i=1, z, 2), a(4)
    print *, a
    if (any(a /= [0, 0, 0, 7])) error stop 11
    if (i /= 1) error stop 12
    a = 0
    read(u, *) (a(i), i=z, 1, -1), a(3)
    print *, a
    if (any(a /= [0, 0, 8, 0])) error stop 13
    if (i /= 0) error stop 14
    close(u)

    ! Unformatted scratch file
    open(newunit=u, status='scratch', form='unformatted')
    write(u) 10, 30
    write(u) 40, 30, 20, 10
    rewind(u)
    a = 0
    read(u) (a(i), i=1, n, 2)
    print *, a
    if (any(a /= [10, 0, 30, 0])) error stop 4
    a = 0
    read(u) (a(i), i=n, 1, -1)
    print *, a
    if (any(a /= [10, 20, 30, 40])) error stop 5
    close(u)

    ! Allocatable array
    allocate(b(n))
    open(newunit=u, status='scratch')
    write(u, *) 10, 30
    write(u, *) 40, 30, 20, 10
    rewind(u)
    b = 0
    read(u, *) (b(i), i=1, n, inc)
    print *, b
    if (any(b /= [10, 0, 30, 0])) error stop 6
    b = 0
    read(u, *) (b(i), i=n, 1, -1)
    print *, b
    if (any(b /= [10, 20, 30, 40])) error stop 7
    close(u)

    ! Internal file
    s = '10 30'
    a = 0
    read(s, *) (a(i), i=1, n, 2)
    print *, a
    if (any(a /= [10, 0, 30, 0])) error stop 8
    s = '40 30 20 10'
    a = 0
    read(s, *) (a(i), i=n, 1, -1)
    print *, a
    if (any(a /= [10, 20, 30, 40])) error stop 9
    b = 0
    read(s, *) (b(i), i=n, 1, -inc)
    print *, b
    if (any(b /= [0, 30, 0, 40])) error stop 10
end program
