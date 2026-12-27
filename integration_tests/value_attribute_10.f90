! A character dummy argument with the VALUE attribute is a copy
module value_attribute_10_mod
    implicit none
    character(4) :: c = "abcd"
contains
    subroutine fixed(a)
        character(4), value :: a
        c = "!!!!"
        if (a /= "abcd") error stop 1
        a = "zzzz"
    end subroutine
    recursive subroutine recurse(a, depth)
        character(5), value :: a
        integer, intent(in) :: depth
        character(1) :: old
        old = a(1:1)
        a(1:1) = achar(iachar(a(1:1)) + 1)
        if (depth > 0) call recurse(a, depth - 1)
        if (iachar(a(1:1)) /= iachar(old) + 1) error stop 4
    end subroutine
    integer function digit(a)
        character(1), value :: a
        digit = iachar(a) - iachar("0")
        a = "x"
    end function
end module

program value_attribute_10
    use value_attribute_10_mod
    implicit none
    character(5) :: s = "120  "
    integer :: i, n
    call fixed(c)
    if (c /= "!!!!") error stop 10
    c = "abcd"
    call fixed((c))
    if (c /= "!!!!") error stop 11
    c = "abcd"
    call recurse(s, 3)
    if (s /= "120  ") error stop 14
    ! The argument of the last reference is out of bounds and not evaluated
    n = 0
    i = 1
    do while (i <= 3 .and. digit(s(i:i)) >= 0)
        n = 10*n + digit(s(i:i))
        i = i + 1
    end do
    if (n /= 120) error stop 15
end program
