module implied_do_character_length_01_mod
    implicit none
    ! `repeat` aborts if it is called at run time with one of these values
    integer :: q = -5
    ! The length of each item is known only once the loop is evaluated
    character(4), parameter :: rows(3) = [(repeat(achar(64 + q), 4), q = 1, 3)]
    character(3), parameter :: pairs(4) = [(repeat(achar(96 + q), 2), q = 1, 2), &
        repeat("-", 2), repeat("+", 2)]
    character(5) :: bars(5) = [character(5) :: (repeat("*", q), q = 1, 5)]
end module

program implied_do_character_length_01
    use implied_do_character_length_01_mod
    implicit none
    integer :: i = -5, j = -7
    character(*), parameter :: name = "alpha   "
    character(4), parameter :: nested(4) = &
        [((repeat(achar(48 + 2*i + j), 3), j = 0, 1), i = 1, 2)]
    character(6), parameter :: trimmed(2) = [(trim(name), i = 1, 2)]
    character(3), parameter :: bracketed(2) = &
        [character(3) :: (trim(achar(119 + i) // " ") // "]", i = 1, 2)]
    character(3), parameter :: shrunk(3) = [character(3) :: (repeat("ab", i), i = 1, 3)]
    character(4), parameter :: mixed(4) = &
        [character(4) :: ("wxyz", repeat("v", i), i = 1, 2)]
    character(3), parameter :: with_nul(2) = &
        [character(3) :: (repeat(achar(0), i) // "e", i = 1, 2)]
    character(2, 4), parameter :: kind4(2) = [(repeat(char(960 + i, 4), 2), i = 1, 2)]
    character(3, 4), parameter :: kind4_mixed(3) = &
        [character(3, 4) :: (repeat(char(960 + i, 4), i), i = 1, 3)]
    character(2), parameter :: none(0) = [character(2) :: (repeat("a", i), i = 1, 0)]

    ! Loops without iterations before, between and after other items
    character(3), parameter :: between(2) = ["def", ("abc", i = 1, 0), "ghi"]
    character(3) :: before(2) = [("ab", i = 1, 0), ("cd", i = 1, 2)]
    character(*), parameter :: letters(2) = [(achar(64 + i), i = 1, 0), "x", "y"]
    character(2), parameter :: folded(1) = [(repeat("a", 2), i = 1, 0), "xy"]
    character(*), parameter :: empty(0) = [("abcd", i = 1, 0)]
    character(*), parameter :: some_empty(3) = &
        [((repeat(achar(64 + i), 3), j = 2, i), i = 1, 3)]
    character(*), parameter :: all_empty(1) = &
        [((achar(64 + j) // "bc", j = 1, 0), i = 1, 2), "uvw"]
    integer, parameter :: length = len([("cd", i = 1, 0)])

    if (any(rows /= ["AAAA", "BBBB", "CCCC"])) error stop 1
    if (any(pairs /= ["aa ", "bb ", "-- ", "++ "])) error stop 2
    if (any(bars /= ["*    ", "**   ", "***  ", "**** ", "*****"])) error stop 3
    if (any(nested /= ["222 ", "333 ", "444 ", "555 "])) error stop 4
    if (any(trimmed /= ["alpha ", "alpha "])) error stop 5
    if (any(bracketed /= ["x] ", "y] "])) error stop 6
    if (any(shrunk /= ["ab ", "aba", "aba"])) error stop 7
    if (any(mixed /= ["wxyz", "v   ", "wxyz", "vv  "])) error stop 8
    if (iachar(with_nul(1)(1:1)) /= 0) error stop 9
    if (with_nul(1)(2:3) /= "e ") error stop 10
    if (iachar(with_nul(2)(2:2)) /= 0 .or. with_nul(2)(3:3) /= "e") error stop 11
    if (size(none) /= 0) error stop 12

    ! The variable can still be changed
    bars(2) = "-----"
    if (bars(2) /= "-----" .or. bars(3) /= "***") error stop 13

    if (any(between /= ["def", "ghi"])) error stop 14
    if (any(before /= "cd ")) error stop 15
    if (len(letters) /= 1 .or. any(letters /= ["x", "y"])) error stop 16
    if (folded(1) /= "xy") error stop 17
    if (len(empty) /= 4 .or. size(empty) /= 0) error stop 18
    if (len(some_empty) /= 3 .or. any(some_empty /= ["BBB", "CCC", "CCC"])) error stop 19
    if (len(all_empty) /= 3 .or. all_empty(1) /= "uvw") error stop 20
    if (length /= 2) error stop 21

    if (ichar(kind4(1)(2:2)) /= 961 .or. ichar(kind4(2)(1:1)) /= 962) error stop 22
    if (ichar(kind4_mixed(1)(1:1)) /= 961 .or. kind4_mixed(1)(2:3) /= 4_"  ") error stop 23
    if (ichar(kind4_mixed(2)(2:2)) /= 962 .or. kind4_mixed(2)(3:3) /= 4_" ") error stop 24
    if (ichar(kind4_mixed(3)(3:3)) /= 963) error stop 25
    print *, "ok"
end program
