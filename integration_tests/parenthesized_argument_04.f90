! A function in the subscripts or in the substring bounds of a variable in
! parentheses, which is an actual argument, is evaluated once.
module parenthesized_argument_04_mod
    implicit none
    type :: item
        integer :: n = 0
        integer :: v(3) = 0
        character(len=3) :: name = ""
    end type
    integer :: last = 0
contains
    integer function next()
        last = last + 1
        next = last
    end function

    subroutine check(x, expected)
        integer, intent(in) :: x(:), expected(:)
        if (size(x) /= size(expected)) error stop 1
        if (any(x /= expected)) error stop 2
        if (last /= 3) error stop 3
        last = 2
    end subroutine

    subroutine check_explicit(x, n, expected)
        integer, intent(in) :: n, x(n), expected(n)
        if (any(x /= expected)) error stop 4
        if (last /= 3) error stop 5
        last = 2
    end subroutine

    subroutine check_words(x, expected)
        character(len=*), intent(in) :: x(:), expected(:)
        if (size(x) /= size(expected) .or. len(x) /= len(expected)) error stop 6
        if (any(x /= expected)) error stop 7
        if (last /= 3) error stop 8
        last = 2
    end subroutine

    subroutine check_word(x, expected)
        character(len=*), intent(in) :: x, expected
        if (len(x) /= len(expected)) error stop 9
        if (x /= expected) error stop 10
        if (last /= 3) error stop 11
        last = 2
    end subroutine

    subroutine check_items(x, expected)
        type(item), intent(in) :: x(:)
        integer, intent(in) :: expected(:)
        if (size(x) /= size(expected)) error stop 12
        if (any(x%n /= expected)) error stop 13
        if (last /= 3) error stop 14
        last = 2
    end subroutine

    subroutine check_item(x, expected)
        type(item), intent(in) :: x
        integer, intent(in) :: expected
        if (x%n /= expected) error stop 15
        if (last /= 3) error stop 16
        last = 2
    end subroutine

    integer function total(x)
        integer, intent(in) :: x(:)
        total = sum(x)
    end function
end module

program parenthesized_argument_04
    use parenthesized_argument_04_mod
    implicit none
    integer :: a(5) = [1, 2, 3, 4, 5], m(4, 4), i
    character(len=4) :: w(4) = ["abcd", "efgh", "ijkl", "mnop"]
    type(item) :: s(4)

    m = reshape([(i, i = 1, 16)], [4, 4])
    do i = 1, 4
        s(i)%n = 10 * i
        s(i)%v = [i, i + 1, i + 2]
    end do
    s%name = ["abc", "def", "ghi", "jkl"]

    last = 2
    call check((a(1:next())), [1, 2, 3])
    call check((a(next():)), [3, 4, 5])
    call check((a(5:1:-next())), [5, 2])
    call check((a([next(), 1])), [3, 1])
    call check((m(next(), :)), [3, 7, 11, 15])
    call check_explicit((a(1:next())), 3, [1, 2, 3])
    call check_words((w(1:next())), ["abcd", "efgh", "ijkl"])
    call check_word((w(next())), "ijkl")
    call check_word((w(2)(2:next())), "fg")
    call check_items((s(1:next())), [10, 20, 30])
    call check_item((s(next())), 30)
    call check((s(1:next())%n), [10, 20, 30])
    call check((s(next())%v), [3, 4, 5])
    call check((s(2)%v(1:next())), [2, 3, 4])
    call check_words((s(1:next())%name), ["abc", "def", "ghi"])

    if (total((a(1:next()))) /= 6) error stop 17
    if (last /= 3) error stop 18
    print *, "ok"
end program
