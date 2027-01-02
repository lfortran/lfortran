! A formatted READ whose items depend on earlier ones: the format items after
! an unlimited group are not processed when the input list ends in the group
program read_input_item_order_02
    implicit none
    integer :: n, m, a(4), u, ios
    character(8) :: lines(3) = [character(8) :: ' 2 11 12', ' 1 21', '99']

    open(newunit=u, status='scratch')
    write(u, '(a)') lines
    rewind(u)
    a = -1
    n = 1
    read(u, '(i2,*(i3),/)') n, a(n:n+1)
    if (n /= 2 .or. any(a /= [-1, 11, 12, -1])) error stop 1
    read(u, '(i2,*(1x,i2),//)') n, a(1:n)
    if (n /= 1 .or. any(a /= [21, 11, 12, -1])) error stop 2
    read(u, '(i2)', iostat=ios) m
    if (ios /= 0 .or. m /= 99) error stop 3

    ! The same in groups, where the column matters
    rewind(u)
    read(u, '(i2,*(2(i3)),t1)', advance='no') n, a(n+1:n+2)
    if (n /= 2 .or. a(3) /= 11 .or. a(4) /= 12) error stop 4
    read(u, '(a)', iostat=ios) lines(1)
    if (ios /= 0 .or. lines(1) /= '') error stop 5
    close(u)

    read(lines(2:3), '(i2,*(i3,:,/,i2))') n, a(n:n+1)
    if (n /= 1 .or. a(1) /= 21 .or. a(2) /= 99) error stop 6
    print *, 'ok'
end program
