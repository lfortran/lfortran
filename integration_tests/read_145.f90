program read_145
    ! A field after the end of an internal file gets blanks, as PAD='YES' is
    ! the default. It is not the end of the file.
    implicit none
    character(len=6) :: s = 'abcdef', t(2) = ['123456', '789012']
    character(len=2) :: a, b
    character(len=6) :: c
    character(len=3) :: r(4) = ['abc', 'def', 'ghi', 'jkl']
    character(len=2) :: d(4)
    integer :: i, j, ios
    real :: x

    b = '##'
    read(s, '(a6,a2)') c, b
    if (c /= 'abcdef' .or. b /= ' ') error stop 1
    a = '##'
    b = '##'
    read(s, '(6x,a2,a2)', iostat=ios) a, b
    if (ios /= 0 .or. a /= ' ' .or. b /= ' ') error stop 2
    i = 5
    x = 5
    read(s, '(t7,i2,f4.1)', iostat=ios) i, x
    if (ios /= 0 .or. i /= 0 .or. x /= 0) error stop 3
    b = '##'
    read(s(1:0), '(a2)', iostat=ios) b
    if (ios /= 0 .or. b /= ' ') error stop 4

    ! The last element of an array
    read(t, '(i6,i2)') i, j
    if (i /= 123456 .or. j /= 0) error stop 5
    i = 5
    read(t, '(/,i6,i2)', iostat=ios) j, i
    if (ios /= 0 .or. j /= 789012 .or. i /= 0) error stop 6

    ! X past the end of each element
    d = '##'
    read(r, '(t2,4x,a)', iostat=ios) d
    if (ios /= 0 .or. any(d /= ' ')) error stop 10

    ! An array without elements has no record
    a = '##'
    read(t(1:0), '(a2)', iostat=ios) a
    if (ios >= 0) error stop 11

    ! There is no record after the last one
    read(t, '(i6)', iostat=ios) i, j, i
    if (ios >= 0) error stop 7
    read(s, '(a6,a2,/,a2)', iostat=ios) c, b, a
    if (ios >= 0) error stop 8
    a = '##'
    read(s, '(/,t2,a2)', iostat=ios) a
    if (ios >= 0) error stop 9

    print *, 'ok'
end program read_145
