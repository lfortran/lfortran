! A function in a bound of a substring that is an operand of a concatenation
! is evaluated once, also when it returns another value each time.
module string_concat_evaluation_02_mod
    implicit none
    integer :: calls = 0
contains
    integer function next()
        calls = calls + 1
        next = calls + 1
    end function

    integer function pick(k)
        integer, intent(in) :: k
        calls = calls + 1
        pick = k
    end function

    pure integer function twice(k)
        integer, intent(in) :: k
        twice = 2*k
    end function

    subroutine check(actual, expected, expected_calls)
        character(*), intent(in) :: actual, expected
        integer, intent(in) :: expected_calls
        if (len(actual) /= len(expected)) error stop "length"
        if (actual /= expected) error stop "value"
        if (calls /= expected_calls) error stop "calls"
        calls = 0
    end subroutine

    subroutine declared_length(x, y, k)
        integer, intent(in) :: k
        character(twice(k)), intent(in) :: x
        character(2), intent(in) :: y
        character(twice(k)) :: z
        z = x
        call check(x // y // z, "abcdxyabcd", 0)
    end subroutine
end module

program string_concat_evaluation_02
    use string_concat_evaluation_02_mod
    implicit none
    type :: t
        character(6) :: c = "uvwxyz"
    end type
    character(6) :: s = "abcdef", a(2) = ["abcdef", "ghijkl"]
    character(:), allocatable :: r
    character(20) :: line
    type(t) :: x

    r = s(1:next()) // "|"
    call check(r, "ab|", 1)
    r = "|" // s(next():) // "|"
    call check(r, "|bcdef|", 1)
    call check(s(pick(2):pick(4)) // "|", "bcd|", 2)
    r = s(pick(2):pick(4)) // s(pick(5):pick(5)) // "|"
    call check(r, "bcde|", 4)
    r = x%c(1:next()) // "|"
    call check(r, "uv|", 1)
    r = a(pick(2))(1:pick(3)) // "|"
    call check(r, "ghi|", 2)
    r = trim(s(1:next()) // " ") // "|"
    call check(r, "ab|", 1)
    r = s(pick(5):pick(2)) // "|"
    call check(r, "|", 2)

    write(line, "(a)") s(1:next()) // "|"
    call check(line, "ab|                 ", 1)
    if (s(1:next()) // "y" /= "aby") error stop "comparison"
    call check(s(1:3), "abc", 1)
    associate (q => s(1:next()) // "y")
        call check(q, "aby", 1)
    end associate

    ! The length of the temporary for an array
    write(line, "(2a)") a // s(1:next())
    call check(line, "abcdefabghijklab    ", 1)
    write(line, "(2a)") s(1:next()) // a // "|"
    call check(line, "ababcdef|abghijkl|  ", 1)

    call declared_length("abcdef", "xyz", 2)
end program
