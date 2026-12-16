program c_string_ichar_01
    implicit none

    character(1) :: c
    character(5) :: s
    integer(4) :: code4
    integer(8) :: code8
    integer :: i

    ! Compile-time constant argument
    if (ichar("a") /= 97) error stop 1
    if (ichar(" ") /= 32) error stop 2

    ! Runtime character(1) variable
    c = "a"
    if (ichar(c) /= 97) error stop 3
    c = "Z"
    if (ichar(c) /= 90) error stop 4
    c = " "
    if (ichar(c) /= 32) error stop 5
    c = "0"
    if (ichar(c) /= 48) error stop 6

    ! Non-ASCII byte (>= 128) must not be sign-extended
    c = char(200)
    code4 = ichar(c)
    if (code4 /= 200) error stop 7
    c = char(255)
    if (ichar(c) /= 255) error stop 8

    ! Explicit integer kind=8
    c = "A"
    code8 = ichar(c, kind=8)
    if (code8 /= 65_8) error stop 9
    c = char(200)
    code8 = ichar(c, kind=8)
    if (code8 /= 200_8) error stop 10

    ! Substring / character item argument
    s = "Hello"
    i = 2
    if (ichar(s(i:i)) /= 101) error stop 11
    if (ichar(s(1:1)) /= 72) error stop 12

    ! Arithmetic expressions (operator precedence)
    c = "d"
    if (ichar(c) - ichar("a") /= 3) error stop 13
    if (ichar(c) + 1 /= 101) error stop 14

    ! Assumed-length dummy argument
    call check_first_char("xyz", 120)

    print *, "ok"
contains

    subroutine check_first_char(str, expected)
        character(*), intent(in) :: str
        integer, intent(in) :: expected
        if (ichar(str(1:1)) /= expected) error stop 15
    end subroutine

end program
