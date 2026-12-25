! Formatted and list-directed output of arrays of character(kind=4) (#16845)
program character_kind4_write_array_01
    implicit none
    character(kind=4, len=2) :: a(3), m(2, 2)
    character(kind=4, len=1) :: greek(3)
    character(kind=4, len=2), allocatable :: d(:)
    character(len=40) :: line
    character(kind=4, len=40) :: wide
    integer :: i

    a(1) = 4_"ab"
    a(2) = 4_"cd"
    a(3) = 4_"ef"
    write (line, "(3(a,1x))") a
    if (line /= "ab cd ef") error stop 1
    write (line, "(3(a,1x))") (a(i), i = 1, 3)
    if (line /= "ab cd ef") error stop 2
    write (line, *) a
    if (adjustl(line) /= "abcdef") error stop 3
    write (line, "(2(a,1x))") a(1:3:2)
    if (line /= "ab ef") error stop 4
    write (line, "(i1,3a,i1)") 1, a, 2
    if (line /= "1abcdef2") error stop 5

    m(1, 1) = 4_"pq"
    m(2, 1) = 4_"rs"
    m(1, 2) = 4_"tu"
    m(2, 2) = 4_"vw"
    write (line, "(4(a,1x))") m
    if (line /= "pq rs tu vw") error stop 6

    allocate (d(2))
    d(1) = 4_"gh"
    d(2) = 4_"ij"
    write (line, "(2(a,1x))") d
    if (line /= "gh ij") error stop 7

    write (line, "(3(a,1x))") pairs([1, 2, 3])
    if (line /= "bb cc dd") error stop 8
    write (line, "(2(a,1x))") list(2)
    if (line /= "bx cx") error stop 9
    write (line, *) list(2)
    if (adjustl(line) /= "bxcx") error stop 10

    greek(1) = char(945, kind=4)
    greek(2) = char(946, kind=4)
    greek(3) = char(8364, kind=4)
    write (wide, "(3(a,1x))") greek
    if (ichar(wide(1:1)) /= 945) error stop 11
    if (ichar(wide(3:3)) /= 946) error stop 12
    if (ichar(wide(5:5)) /= 8364) error stop 13

    print "(3(a,1x))", a
    print *, a
contains
    elemental function pairs(k) result(r)
        integer, intent(in) :: k
        character(kind=4, len=2) :: r
        r = repeat(char(iachar("a") + k, kind=4), 2)
    end function

    function list(n) result(r)
        integer, intent(in) :: n
        character(kind=4, len=2) :: r(n)
        integer :: k
        do k = 1, n
            r(k) = char(iachar("a") + k, kind=4) // 4_"x"
        end do
    end function
end program
