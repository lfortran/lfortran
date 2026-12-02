module array_section_substring_02_mod
    implicit none
    character(len=3), parameter :: animals(4) = ["dog", "cat", "dot", "cow"]
contains
    integer function count_true(mask) result(n)
        logical, intent(in) :: mask(:)
        n = count(mask)
    end function count_true
end module array_section_substring_02_mod

program array_section_substring_02
    ! Comparing and joining substrings of sections of named constants
    use array_section_substring_02_mod, only: animals, count_true
    implicit none
    character(len=3), parameter :: words(3) = ["dog", "cat", "dot"]
    character(*), parameter :: names(3) = ["dog", "cat", "dot"]
    character(len=3), parameter :: shifted(0:2) = ["dog", "cat", "dot"]
    character(len=3), parameter :: grid(2,2) = reshape(["dog", "cat", "eel", "cow"], [2,2])
    character(len=3) :: plain(3) = ["dog", "cat", "dot"]
    logical :: starts_d(3), two(2)
    character(len=2) :: joined(3)

    starts_d = words(:)(1:1) == "d"
    if (.not. starts_d(1) .or. starts_d(2) .or. .not. starts_d(3)) error stop
    starts_d = names(:)(1:1) == "d"
    if (.not. starts_d(1) .or. starts_d(2) .or. .not. starts_d(3)) error stop
    starts_d = shifted(:)(1:1) == "d"
    if (.not. starts_d(1) .or. starts_d(2) .or. .not. starts_d(3)) error stop
    starts_d = words(:)(1:1) /= "d"
    if (starts_d(1) .or. .not. starts_d(2) .or. starts_d(3)) error stop
    starts_d = words(3:1:-1)(1:1) == "c"
    if (starts_d(1) .or. .not. starts_d(2) .or. starts_d(3)) error stop
    starts_d = words(:)(2:3) == plain(:)(2:3)
    if (.not. all(starts_d)) error stop
    starts_d = words(:)(2:3) == names(:)(2:3)
    if (.not. all(starts_d)) error stop
    two = words(1:2)(1:1) == "d"
    if (.not. two(1) .or. two(2)) error stop
    two = grid(2,:)(1:1) == "c"
    if (.not. all(two)) error stop
    two = grid(:,2)(1:1) == "c"
    if (two(1) .or. .not. two(2)) error stop
    joined = words(:)(1:1) // "x"
    if (joined(1) /= "dx" .or. joined(2) /= "cx" .or. joined(3) /= "dx") error stop
    if (count(words(:)(1:1) == "d") /= 2) error stop
    if (.not. any(words(:)(3:3) == "t")) error stop
    if (count_true(words(:)(1:1) == "d") /= 2) error stop
    if (count_true(animals(:)(1:1) == "c") /= 2) error stop
    if (count_true(animals(2:4:2)(2:2) == "a") /= 1) error stop
    if (size(words(:)(1:1) == "d") /= 3) error stop
    print *, words(:)(1:1) == "d"
    print *, names(:)(1:1) == "d", shifted(:)(1:1) == "d", words(1:2)(1:1) == "d"
    print *, words(:)(1:1) // "x"
end program array_section_substring_02
