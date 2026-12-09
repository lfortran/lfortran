program c_string_compare_01
    implicit none
    character(1) :: a
    character(2) :: ab, a_bang, a_tab
    character(4) :: ab_pad
    character(20) :: ab_long
    character(1) :: hi, lo
    character(len=:), allocatable :: empty, spaces

    ! Trailing blank padding (different lengths)
    a = "a"
    if (.not. (a == "a ")) error stop 1
    if (a /= "a ") error stop 2
    if (a < "a ") error stop 3
    if (a > "a ") error stop 4
    if (.not. (a <= "a ")) error stop 5
    if (.not. (a >= "a ")) error stop 6

    if (.not. ("a   " == a)) error stop 7
    if ("a   " /= a) error stop 8

    ab = "ab"
    ab_pad = "ab  "
    ab_long = "ab"
    if (.not. (ab == ab_pad)) error stop 9
    if (ab /= ab_pad) error stop 10
    if (.not. (ab == ab_long)) error stop 11
    if (.not. (ab_long == ab)) error stop 12
    if (.not. (ab <= ab_long .and. ab >= ab_long)) error stop 13

    ! Empty string vs spaces
    empty = ""
    spaces = "   "
    if (.not. (empty == spaces)) error stop 14
    if (.not. (spaces == empty)) error stop 15
    if (empty /= spaces) error stop 16
    if (empty < spaces .or. empty > spaces) error stop 17
    if (.not. (empty <= spaces .and. empty >= spaces)) error stop 18

    ! Character above space ('!' = 33 > ' ' = 32)
    a_bang = "a!"
    if (.not. (a < a_bang)) error stop 19
    if (.not. (a <= a_bang)) error stop 20
    if (a > a_bang .or. a >= a_bang .or. a == a_bang) error stop 21
    if (.not. (a /= a_bang)) error stop 22
    if (.not. (a_bang > a)) error stop 23
    if (.not. (a_bang >= a)) error stop 24

    ! Character below space (TAB = 9 < ' ' = 32)
    a_tab = "a" // achar(9)
    if (.not. (a > a_tab)) error stop 25
    if (.not. (a >= a_tab)) error stop 26
    if (a < a_tab .or. a <= a_tab .or. a == a_tab) error stop 27
    if (.not. (a /= a_tab)) error stop 28
    if (.not. (a_tab < a)) error stop 29
    if (.not. (a_tab <= a)) error stop 30

    ! Unsigned character comparison (200 > 122 'z' > 32 ' ')
    hi = achar(200)
    lo = "z"
    if (.not. (hi > lo)) error stop 31
    if (.not. (lo < hi)) error stop 32
    if (.not. (hi > empty)) error stop 33
    if (.not. (empty < hi)) error stop 34

    ! Lexicographical ordering
    if (.not. (ab < "ac")) error stop 35
    if (.not. (ab < "abc")) error stop 36
    if (.not. ("az" > ab_pad)) error stop 37

    print *, "ok"
end program
