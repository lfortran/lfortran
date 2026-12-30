! Substrings of the elements of a named constant in initial values of variables
! of a procedure and of a BLOCK construct, also next to REPEAT
program implied_do_substring_02
    implicit none
    call check()
    call check()
    block
        character(3), parameter :: day(3) = ["Mon", "Tue", "Wed"]
        integer :: i
        character(3) :: x(2) = [(day(i)(1:3), i = 1, 2)]
        character(3) :: y(2) = [(repeat("a", i)//repeat("b", 3-i), i = 1, 2)]
        character(3) :: z(4) = [(day(i)(1:3), i = 1, 2), &
            (repeat("a", i)//repeat("b", 3-i), i = 1, 2)]
        if (x(1) /= "Mon" .or. x(2) /= "Tue") error stop 1
        if (y(1) /= "abb" .or. y(2) /= "aab") error stop 2
        if (any(z /= ["Mon", "Tue", "abb", "aab"])) error stop 3
    end block
    print *, "ok"
contains
    subroutine check()
        character(3), parameter :: day(3) = ["Mon", "Tue", "Wed"]
        integer :: i
        character(3) :: x(2) = [(day(i)(1:3), i = 1, 2)]
        character(3) :: y(2) = [(repeat("a", i)//repeat("b", 3-i), i = 1, 2)]
        character(3) :: z(4) = [(day(i)(1:3), i = 1, 2), &
            (repeat("a", i)//repeat("b", 3-i), i = 1, 2)]
        if (x(1) /= "Mon" .or. x(2) /= "Tue") error stop 4
        if (y(1) /= "abb" .or. y(2) /= "aab") error stop 5
        if (any(z /= ["Mon", "Tue", "abb", "aab"])) error stop 6
    end subroutine
end program
