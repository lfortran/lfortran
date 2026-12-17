! r*c repeat counts with character constants in namelist input (#20605)
program namelist_repeat_01
    implicit none
    character(len=8) :: c(4), s(3)
    integer :: n(3)
    namelist /nl/ c, s, n
    integer :: u, ios

    c = '?'
    s = '?'
    n = 0
    open(newunit=u, status='scratch')
    write(u, '(a)') "&nl c = 4*'hll' /"
    rewind(u)
    read(u, nml=nl)
    close(u)
    if (any(c /= 'hll')) error stop 1

    c = '?'
    open(newunit=u, status='scratch')
    write(u, '(a)') '&nl c = 2*"ab", 2*"cd" /'
    rewind(u)
    read(u, nml=nl, iostat=ios)
    close(u)
    if (ios /= 0) error stop 2
    if (any(c /= ['ab', 'ab', 'cd', 'cd'])) error stop 3

    s = '?'
    open(newunit=u, status='scratch')
    write(u, '(a)') "&nl s = 1*'pt' /"
    rewind(u)
    read(u, nml=nl)
    close(u)
    if (s(1) /= 'pt' .or. s(2) /= '?' .or. s(3) /= '?') error stop 4

    c = '?'
    s = '?'
    n = 0
    open(newunit=u, status='scratch')
    write(u, '(a)') "&nl s = 2*'it''s' ! comment"
    write(u, '(a)') "c = 'x', 3*'a b', n = 3*5 /"
    rewind(u)
    read(u, nml=nl)
    close(u)
    if (s(1) /= "it's" .or. s(2) /= "it's" .or. s(3) /= '?') error stop 5
    if (any(c /= ['x  ', 'a b', 'a b', 'a b'])) error stop 6
    if (any(n /= 5)) error stop 7

    print *, "ok"
end program
