! MERGE of character(kind=4), also next to the default kind (#18323)
program character_kind4_merge_01
    implicit none
    character(kind=4, len=2) :: a, b, c
    character(len=2) :: s, t
    character(kind=4, len=2) :: x(3), y(3), z(3)
    logical :: yes

    yes = .true.
    a = 4_"AB"
    b = char(945, kind=4) // char(946, kind=4)
    s = "st"
    t = "uv"

    c = merge(a, b, yes)
    if (c /= 4_"AB") error stop 1
    c = merge(a, b, .not. yes)
    if (ichar(c(1:1)) /= 945) error stop 2
    if (ichar(c(2:2)) /= 946) error stop 3
    if (merge(s, t, yes) /= "st") error stop 4
    if (merge(s, t, .not. yes) /= "uv") error stop 5
    if (kind(merge(a, b, yes)) /= 4) error stop 6
    if (len(merge(a, b, yes)) /= 2) error stop 7
    if (merge(a, 4_"zz", yes) /= 4_"AB") error stop 8
    if (merge(f(), g(), yes) /= 4_"ff") error stop 9

    x = a
    y = b
    z = merge(x, y, [.true., .false., .true.])
    if (z(1) /= 4_"AB") error stop 10
    if (ichar(z(2)(1:1)) /= 945) error stop 11
    if (z(3) /= 4_"AB") error stop 12
    print *, "ok"
contains
    function f() result(r)
        character(kind=4, len=2) :: r
        r = 4_"ff"
    end function
    function g() result(r)
        character(kind=4, len=2) :: r
        r = 4_"gg"
    end function
end program
