! TRANSFER of a character expression to an array evaluates the expression once,
! not again for each element of the result (#22388).
module transfer_char_source_01_mod
    implicit none
    integer :: calls = 0
contains

    function text() result(r)
        character(8) :: r
        calls = calls + 1
        r = "abcdef"
    end function

    integer function number(n)
        integer, intent(in) :: n
        calls = calls + 1
        number = n
    end function

    subroutine check(actual, expected, expected_calls, code)
        character(*), intent(in) :: actual(:), expected
        integer, intent(in) :: expected_calls, code
        integer :: i, n
        n = len(actual)
        if (size(actual)*n /= len(expected)) error stop code
        do i = 1, size(actual)
            if (actual(i) /= expected(n*(i - 1) + 1:n*i)) error stop code
        end do
        if (calls /= expected_calls) error stop code
        calls = 0
    end subroutine

    subroutine check_sources(s, names)
        character(*), intent(in) :: s, names(:)
        character :: a(6)
        character(2) :: pairs(3)
        integer(1) :: codes(6)
        a = transfer(trim(text()), a)
        call check(a, "abcdef", 1, 1)
        a = transfer(s(2:number(7)), a)
        call check(a, "hijklm", 1, 2)
        a = transfer(names(number(2))(:6), a)
        call check(a, "second", 1, 3)
        a = transfer(repeat("x", number(6)), a)
        call check(a, "xxxxxx", 1, 4)
        a = transfer(trim(text()) // s, a, 6)
        call check(a, "abcdef", 1, 5)
        pairs = transfer(trim(text()), pairs)
        call check(pairs, "abcdef", 1, 6)
        codes = transfer(trim(text()), codes)
        call check(achar(codes), "abcdef", 1, 7)
        a = transfer(s(:len_trim(s) - 2), a)
        call check(a, "ghijkl", 0, 8)
    end subroutine

    subroutine check_statements(names)
        character(*), intent(in) :: names(:)
        character :: a(6)
        character, allocatable :: b(:), c(:)
        integer :: i
        a(6:1:-1) = transfer(trim(text()), a)
        call check(a, "fedcba", 1, 9)
        allocate(b(6))
        b = transfer(trim(text()), b)
        call check(b, "abcdef", 1, 10)
        allocate(c, source=transfer(trim(text()), a))
        call check(c, "abcdef", 1, 11)
        call check(transfer(trim(text()), a), "abcdef", 1, 12)
        where (a /= "c") a = transfer(trim(text()), a)
        call check(a, "abccef", 1, 13)
        if (any(transfer(trim(text()), a) /= transfer(trim(text()), b))) error stop 14
        call check(b, "abcdef", 2, 15)
        ! Again in each iteration
        i = 1
        do while (any(transfer(names(number(i))(:6), a) == "f"))
            i = i + 1
        end do
        if (i /= 2) error stop 16
        call check(b, "abcdef", 2, 17)
    end subroutine
end module

program transfer_char_source_01
    use transfer_char_source_01_mod
    implicit none
    call check_sources("ghijklmn", [character(8) :: "first", "second"])
    call check_statements([character(8) :: "first", "second"])
    print *, "ok"
end program
