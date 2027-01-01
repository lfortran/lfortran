! An undelimited slash in a character value of a list-directed READ from an
! internal file ends the value and the input: the later items are null values.
program read_list_directed_string_slash_01
    implicit none
    character(16) :: rec
    character(4) :: c1, c2, c(4)
    integer :: ios, i, n

    rec = '6 a/b 3'
    c = 'old'
    read(rec, *, iostat=ios) c
    if (ios /= 0) error stop 1
    if (c(1) /= '6' .or. c(2) /= 'a') error stop 2
    if (any(c(3:4) /= 'old')) error stop 3
    c = 'old'
    read(rec, *, iostat=ios) (c(i), i = 1, 4)
    if (ios /= 0) error stop 4
    if (c(1) /= '6' .or. c(2) /= 'a') error stop 5
    if (any(c(3:4) /= 'old')) error stop 6

    rec = 'a/b c'
    c2 = 'old'
    n = 5
    read(rec, *) c1, c2, n
    if (c1 /= 'a' .or. c2 /= 'old' .or. n /= 5) error stop 7

    ! Slashes in a delimited constant are data
    rec = "'a/b' ""/c"" d/ e"
    c = 'old'
    read(rec, *, iostat=ios) c
    if (ios /= 0) error stop 8
    if (c(1) /= 'a/b' .or. c(2) /= '/c') error stop 9
    if (c(3) /= 'd' .or. c(4) /= 'old') error stop 10

    print *, "ok"
end program
