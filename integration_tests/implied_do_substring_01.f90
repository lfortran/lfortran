! Substrings of the elements of a named constant array in an implied DO loop in
! a constant expression
module implied_do_substring_01_mod
    implicit none
    integer, private :: i
    character(5), parameter :: city(3) = ["Paris", "Delhi", "Tokyo"]
    character(2), parameter :: mod_const(3) = [(city(i)(1:2), i = 1, 3)]
    character(3), parameter :: dashed(3) = [(city(i)(4:5)//"-", i = 1, 3)]
    character(2) :: mod_var(3) = [(city(i)(2:3), i = 1, 3)]
end module

program implied_do_substring_01
    use implied_do_substring_01_mod
    implicit none
    integer :: i, k
    character(2), parameter :: code(3) = [(city(k)(1:2), k = 1, 3)]
    character(4), parameter :: padded(3) = [character(4) :: (city(k)(1:2), k = 1, 3)]
    character(1), parameter :: first(3) = [(city(4 - k)(:1), k = 1, 3)]
    character(2), parameter :: last(3) = [(city(k)(4:), k = 1, 3)]
    character(2), parameter :: matrix(2, 2) = reshape([(city(k)(1:2), k = 1, 3), "zz"], [2, 2])
    integer, parameter :: letter(3) = [(ichar(city(k)(2:2)), k = 1, 3)]
    character(2), parameter :: empty(0) = [(city(k)(1:2), k = 1, 0)]
    character(2) :: var(3) = [(city(k)(2:3), k = 1, 3)]

    if (any(mod_const /= ["Pa", "De", "To"])) error stop 1
    if (any(dashed /= ["is-", "hi-", "yo-"])) error stop 2
    if (any(mod_var /= ["ar", "el", "ok"])) error stop 3
    if (any(code /= ["Pa", "De", "To"])) error stop 4
    if (any(padded /= ["Pa  ", "De  ", "To  "])) error stop 5
    if (any(first /= ["T", "D", "P"])) error stop 6
    if (any(last /= ["is", "hi", "yo"])) error stop 7
    if (matrix(1, 2) /= "To" .or. matrix(2, 2) /= "zz") error stop 8
    if (any(letter /= [97, 101, 111])) error stop 9
    if (size(empty) /= 0) error stop 10
    if (any(var /= ["ar", "el", "ok"])) error stop 11
    call check()
    print *, "ok"
contains
    subroutine check()
        character(3), parameter :: middle(3) = [(city(i)(2:4), i = 1, 3)]
        character(2), save :: saved(3) = [(city(i)(1:2), i = 1, 3)]
        if (any(middle /= ["ari", "elh", "oky"])) error stop 12
        if (any(saved /= ["Pa", "De", "To"])) error stop 13
    end subroutine
end program
