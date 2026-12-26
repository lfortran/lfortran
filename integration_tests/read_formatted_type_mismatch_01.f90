! A formatted READ whose edit descriptor cannot read the type of an item is an
! error, whether the item is a scalar, an array or in an implied-do loop.
program read_formatted_type_mismatch_01
    implicit none
    integer :: i, n, u, ios
    integer :: a(3)
    real :: x(3)
    real(8) :: d(3)
    complex :: z(2)
    logical :: l(3)
    character(12) :: s = ' 2 3 4'

    n = 3
    x = -1
    d = -1
    z = -1
    read(s, '(3i2)', iostat=ios) (x(i), i=1,n)
    if (ios <= 0 .or. any(x /= -1)) error stop 1
    read(s, '(3i2)', iostat=ios) x(1), x(2)
    if (ios <= 0 .or. any(x /= -1)) error stop 2
    read(s, '(3i2)', iostat=ios) x
    if (ios <= 0 .or. any(x /= -1)) error stop 3
    read(s, '(3i2)', iostat=ios) d(n)
    if (ios <= 0 .or. any(d /= -1)) error stop 4
    read(s, '(4i2)', iostat=ios) (z(i), i=1,n-1)
    if (ios <= 0 .or. any(z /= -1)) error stop 5
    read(s, '(3l2)', iostat=ios) (x(i), i=1,n)
    if (ios <= 0 .or. any(x /= -1)) error stop 6
    l = .true.
    read(s, '(3f2.0)', iostat=ios) (l(i), i=1,n)
    if (ios <= 0 .or. .not. all(l)) error stop 7

    ! The items before the wrong one are read
    n = 0
    read(s, '(3i2)', iostat=ios) n, (x(i), i=1,n)
    if (ios <= 0 .or. n /= 2 .or. any(x /= -1)) error stop 8

    open(newunit=u, status='scratch')
    write(u, '(a)') s
    rewind(u)
    read(u, '(3i2)', err=10) (x(i), i=1,n)
    error stop 9
10  if (any(x /= -1)) error stop 10
    close(u)

    ! Types that fit
    read(s, '(i2,f2.0,i2)', iostat=ios) a(1), x(1), a(2)
    if (ios /= 0 .or. x(1) /= 3 .or. any(a(:2) /= [2, 4])) error stop 11
    print *, "ok"
end program
