! List-directed output of one character(kind=4) value to an internal file (#22001)
program character_kind4_write_internal_01
    implicit none
    character(kind=4, len=3) :: word
    character(len=20) :: line, lines(2)
    character(kind=4, len=10) :: wide
    character(len=2) :: short
    character(len=:), allocatable :: buffer
    integer :: stat

    word = 4_"sun"
    write (line, *) word
    if (adjustl(line) /= "sun") error stop 1
    write (line, *) word // 4_"set"
    if (adjustl(line) /= "sunset") error stop 2
    write (line, *) moon()
    if (adjustl(line) /= "moon") error stop 3
    write (line, *) word, 7
    if (index(line, "sun") == 0 .or. index(line, "7") == 0) error stop 4

    write (wide, *) word
    wide = adjustl(wide)
    if (wide(1:3) /= 4_"sun") error stop 5
    if (len_trim(wide) /= 3) error stop 13
    word = char(945, kind=4) // char(8364, kind=4) // 4_"z"
    write (wide, *) word
    wide = adjustl(wide)
    if (ichar(wide(1:1)) /= 945) error stop 6
    if (ichar(wide(2:2)) /= 8364) error stop 7
    if (wide(3:3) /= 4_"z") error stop 8

    lines = "old"
    write (lines, *) 4_"new"
    if (adjustl(lines(1)) /= "new") error stop 9
    if (lines(2) /= "old") error stop 10

    allocate (character(len=8) :: buffer)
    write (buffer, *) 4_"rain"
    if (adjustl(buffer) /= "rain") error stop 11

    write (short, *, iostat=stat) 4_"long"
    if (stat == 0) error stop 12
    print *, "ok"
contains
    function moon() result(r)
        character(kind=4, len=4) :: r
        r = 4_"moon"
    end function
end program
