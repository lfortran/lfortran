module character_kind_function_01_m
    implicit none
    integer, parameter :: ucs4 = selected_char_kind("ISO_10646")
    integer, parameter :: ascii = kind("a")
contains
    character(kind=ucs4) function wide(code)
        integer, intent(in) :: code
        wide = char(code, kind=ucs4)
    end function

    character(kind=ascii) function narrow(code)
        integer, intent(in) :: code
        narrow = achar(code)
    end function

    character(kind=1) function narrow_literal(code)
        integer, intent(in) :: code
        narrow_literal = achar(code)
    end function

    character(kind=4) function wide_result(code) result(r)
        integer, intent(in) :: code
        r = char(code, kind=ucs4)
    end function

    character(KIND=ucs4, len=3) function kind_len(code)
        integer, intent(in) :: code
        kind_len = repeat(char(code, kind=ucs4), 3)
    end function

    character(len=3, kind=ucs4) function len_kind(code)
        integer, intent(in) :: code
        len_kind = repeat(char(code, kind=ucs4), 3)
    end function

    character(3, ucs4) function positional(code)
        integer, intent(in) :: code
        positional = repeat(char(code, kind=ucs4), 3)
    end function

    character(3, kind=ucs4) function mixed(code)
        integer, intent(in) :: code
        mixed = repeat(char(code, kind=ucs4), 3)
    end function

    character(kind=ascii, len=3) function narrow3(code)
        integer, intent(in) :: code
        narrow3 = repeat(achar(code), 3)
    end function

    elemental character(kind=ucs4, len=2) function pair(code)
        integer, intent(in) :: code
        pair = repeat(char(code, kind=ucs4), 2)
    end function

    character(kind=ucs4) function letters(n)
        integer, intent(in) :: n
        dimension :: letters(n)
        integer :: i
        do i = 1, n
            letters(i) = char(64 + i, kind=ucs4)
        end do
    end function
end module

! The kind in the prefix of a character function
program character_kind_function_01
    use character_kind_function_01_m
    implicit none
    character(len=20) :: line
    logical :: yes
    interface
        character(kind=4) function character_kind_function_01_wide(code)
            integer, intent(in) :: code
        end function
        character(kind=4, len=2) function character_kind_function_01_wide2(code)
            integer, intent(in) :: code
        end function
    end interface

    if (len(wide(65)) /= 1) error stop 1
    if (kind(wide(65)) /= ucs4) error stop 2
    if (ichar(wide(945)) /= 945) error stop 3

    if (len(narrow(65)) /= 1) error stop 4
    if (kind(narrow(65)) /= ascii) error stop 5
    if (narrow(66) /= "B") error stop 6

    if (len(narrow_literal(65)) /= 1) error stop 7
    if (kind(narrow_literal(65)) /= 1) error stop 8
    if (narrow_literal(67) /= "C") error stop 9

    if (len(wide_result(65)) /= 1) error stop 10
    if (kind(wide_result(65)) /= ucs4) error stop 11
    if (ichar(wide_result(8364)) /= 8364) error stop 12

    if (len(kind_len(65)) /= 3) error stop 13
    if (kind(kind_len(65)) /= ucs4) error stop 14
    if (kind_len(66) /= ucs4_"BBB") error stop 15

    if (len(len_kind(65)) /= 3) error stop 16
    if (kind(len_kind(65)) /= ucs4) error stop 17
    if (len_kind(67) /= ucs4_"CCC") error stop 18

    if (len(positional(65)) /= 3) error stop 19
    if (kind(positional(65)) /= ucs4) error stop 20
    if (positional(68) /= ucs4_"DDD") error stop 21

    if (len(mixed(65)) /= 3) error stop 22
    if (kind(mixed(65)) /= ucs4) error stop 23
    if (mixed(69) /= ucs4_"EEE") error stop 24

    if (len(narrow3(65)) /= 3) error stop 25
    if (kind(narrow3(65)) /= ascii) error stop 26
    if (narrow3(70) /= "FFF") error stop 27

    if (len(character_kind_function_01_wide(65)) /= 1) error stop 28
    if (kind(character_kind_function_01_wide(65)) /= ucs4) error stop 29
    if (ichar(character_kind_function_01_wide(946)) /= 946) error stop 30

    if (len(character_kind_function_01_wide2(65)) /= 2) error stop 31
    if (kind(character_kind_function_01_wide2(65)) /= ucs4) error stop 32
    if (character_kind_function_01_wide2(71) /= ucs4_"GG") error stop 33

    ! output and MERGE of such results
    write (line, "(3(a,1x))") pair([65, 66, 67])
    if (line /= "AA BB CC") error stop 34
    write (line, "(3(a,1x))") letters(3)
    if (line /= "A B C") error stop 35
    write (line, *) wide(72)
    if (adjustl(line) /= "H") error stop 36
    yes = .true.
    if (merge(wide(73), wide(74), yes) /= ucs4_"I") error stop 37
    if (merge(wide(73), wide(74), .not. yes) /= ucs4_"J") error stop 38
    print *, "ok"
end program

character(kind=4) function character_kind_function_01_wide(code)
    implicit none
    integer, intent(in) :: code
    character_kind_function_01_wide = char(code, kind=4)
end function

character(kind=4, len=2) function character_kind_function_01_wide2(code)
    implicit none
    integer, intent(in) :: code
    character_kind_function_01_wide2 = repeat(char(code, kind=4), 2)
end function
