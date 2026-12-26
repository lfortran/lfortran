! A formatted READ whose loop bounds use values read earlier in the same
! statement is one data transfer: the format continues from item to item.
program read_formatted_dependent_01
    implicit none
    integer :: u, n, m, i, k, a(6), a0(0:4)
    integer, allocatable :: b(:)
    real(8) :: x(4), y
    character(4) :: c(3)
    character(40) :: s, r(4)
    logical :: l(3)
    complex :: z(2)

    open(newunit=u, file='read_formatted_dependent_01.txt', status='replace')
    write(u, '(a)') ' 3  11  22  33'
    write(u, '(a)') ' 77'
    write(u, '(a)') ' 3  1.50  2.50  3.50  4.5'
    write(u, '(a)') ' 3aaaabbbbcccc'
    write(u, '(a)') ' 2TF  1.0  2.0  3.0  4.0'
    write(u, '(a)') ' 78'
    rewind(u)

    a = 0
    read(u, '(i2,3i4)') n, (a(i), i=1,n)
    if (n /= 3 .or. i /= 4) error stop 1
    if (any(a /= [11, 22, 33, 0, 0, 0])) error stop 2
    read(u, *) k
    if (k /= 77) error stop 3
    read(u, '(i2,3f6.2,f5.1)') n, (x(i), i=1,n), y
    if (any(x(:3) /= [1.5d0, 2.5d0, 3.5d0]) .or. y /= 4.5d0) error stop 4
    read(u, '(i2,3a4)') n, (c(i), i=1,n)
    if (any(c /= ['aaaa', 'bbbb', 'cccc'])) error stop 5
    l = .true.
    read(u, '(i2,2l1,4f5.1)') n, (l(i), i=1,n), (z(i), i=1,n)
    if (.not. l(1) .or. l(2) .or. .not. l(3)) error stop 6
    if (any(z /= [(1., 2.), (3., 4.)])) error stop 7
    read(u, '(i3)') k
    if (k /= 78) error stop 8

    ! Format reversion, with and without a group
    rewind(u)
    write(u, '(a)') ' 5 1 2'
    write(u, '(a)') ' 3 4 9'
    write(u, '(a)') ' 5 6 7'
    write(u, '(a)') ' 8'
    rewind(u)
    a = 0
    read(u, '(3i2)') n, (a(i), i=1,n), k
    if (any(a /= [1, 2, 3, 4, 9, 0]) .or. k /= 5) error stop 9
    rewind(u)
    a = 0
    read(u, '(i2,2(i2))') n, (a(i), i=1,n)
    if (any(a /= [1, 2, 3, 4, 5, 0])) error stop 10
    read(u, '(i2)') k
    if (k /= 8) error stop 11
    close(u, status='delete')

    ! Repeated and nested groups, and an unlimited group
    s = ' 4 110. 220. 330. 440.'
    a = 0
    x = 0
    read(s, '(i2,2(2(i2,f3.0)))') n, (a(i), x(i), i=1,n)
    if (any(a /= [1, 2, 3, 4, 0, 0])) error stop 12
    if (any(x /= [10, 20, 30, 40])) error stop 13
    s = ' 4 1, 2, 3, 4, 5'
    allocate(b(5))
    read(s, '(i2,*(i2,1x))') n, (b(i), i=1,n), b(n+1)
    if (any(b /= [1, 2, 3, 4, 5])) error stop 14

    ! Control edits between dependent items are processed once
    s = ' 2   7 8'
    a = 0
    read(s, '(i2,2x,tl1,1x,2i2)') n, (a(i), i=1,n)
    if (any(a(:2) /= [7, 8])) error stop 15
    s = ' 2 9 7 8'
    read(s, '(i2,t5,i2,tl4,i2,tr2,i2)') n, (a(i), i=1,n), k
    if (any(a(:2) /= [7, 9]) .or. k /= 8) error stop 16
    s = ' 2 1 2 1 2'
    read(s, '(i2,bz,2i2,bn,2i2)') n, (a(i), i=1,n), k, m
    if (any(a(:2) /= [1, 2]) .or. k /= 1 .or. m /= 2) error stop 17
    s = ' 21 2 1 2 '
    read(s, '(i2,bz,2i2,bn,2i2)') n, (a(i), i=1,n), k, m
    if (any(a(:2) /= [10, 20]) .or. k /= 1 .or. m /= 2) error stop 18
    s = ' 2 150 250 350'
    read(s, '(i2,2p,2f4.0,0p,f4.0)') n, (x(i), i=1,n), y
    if (any(abs(x(:2) - [1.5d0, 2.5d0]) > 1d-12) .or. y /= 350) error stop 19

    ! An array of records, "/" and reversion to the next record
    r = [character(40) :: ' 3 x', ' 1 2', ' 3 4', ' 5']
    a0 = 0
    read(r, '(i2,/,(2i2))') n, (a0(i), i=0,n)
    if (any(a0 /= [1, 2, 3, 4, 0])) error stop 20
    r = [character(40) :: ' 1 2', ' 3 4', ' 5 6', ' 7 8']
    a = 0
    read(r, '(i2)') n, (a(i), i=1,n+2)
    if (any(a(:3) /= [3, 5, 7])) error stop 21

    ! No iterations
    a = 5
    s = ' 0 8'
    read(s, '(2i2)') n, (a(i), i=1,n), k
    if (n /= 0 .or. i /= 1 .or. any(a /= 5) .or. k /= 8) error stop 22
    print *, "ok"
end program
