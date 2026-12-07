! A named constant made by an implied-do whose item is an array section
program implied_do_section_02
    implicit none
    integer, parameter :: a(5) = [1, 2, 3, 4, 5]
    integer, parameter :: m(2,3) = reshape([1, 2, 3, 4, 5, 6], [2, 3])
    real, parameter :: r(4) = [1.5, 2.5, 3.5, 4.5]
    character(2), parameter :: s(3) = ["ab", "cd", "ef"]
    integer :: i, j
    integer, parameter :: v1(*) = [(a(i:i+1), i = 1, 3)]
    integer, parameter :: v2(*) = [(a(i:3), i = 1, 5)]
    integer, parameter :: v3(*) = [(a(5:i:-2), i = 1, 2)]
    integer, parameter :: v4(*) = [(m(1, i:), i = 1, 3)]
    integer, parameter :: v5(*) = [(m(1:2, 1:i), i = 1, 2)]
    integer, parameter :: v6(*) = [(a(1:i), (j, j = 1, i), i = 1, 3)]
    integer, parameter :: v7(*) = [0, (a(i:i+1), -i, i = 1, 2), 9]
    real, parameter :: v8(*) = [(r(i:i+1), i = 1, 3, 2)]
    character(2), parameter :: v9(*) = [(s(i:i+1), i = 1, 2)]
    integer, parameter :: n = v1(6)
    print *, v1
    print *, v6
    if (size(v1) /= 6 .or. any(v1 /= [1, 2, 2, 3, 3, 4])) error stop 1
    if (size(v2) /= 6 .or. any(v2 /= [1, 2, 3, 2, 3, 3])) error stop 2
    if (size(v3) /= 5 .or. any(v3 /= [5, 3, 1, 5, 3])) error stop 3
    if (size(v4) /= 6 .or. any(v4 /= [1, 3, 5, 3, 5, 5])) error stop 4
    if (size(v5) /= 6 .or. any(v5 /= [1, 2, 1, 2, 3, 4])) error stop 5
    if (size(v6) /= 12 .or. any(v6 /= [1, 1, 1, 2, 1, 2, 1, 2, 3, 1, 2, 3])) error stop 6
    if (size(v7) /= 8 .or. any(v7 /= [0, 1, 2, -1, 2, 3, -2, 9])) error stop 7
    if (size(v8) /= 4 .or. any(v8 /= r)) error stop 8
    if (size(v9) /= 4 .or. any(v9 /= ["ab", "cd", "cd", "ef"])) error stop 9
    if (n /= 4 .or. v1(6) /= 4 .or. v6(12) /= 3) error stop 10
end program
