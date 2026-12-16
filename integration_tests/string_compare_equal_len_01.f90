program string_compare_equal_len_01
    implicit none

    character(len=0) :: s0_a, s0_b
    character(len=1) :: s1_a, s1_b
    character(len=4) :: s4_a, s4_b
    character(len=12) :: s12_a, s12_b, label_
    character(len=12) :: clock_label(5)
    character(len=32) :: s32_a, s32_b
    integer :: n, found

    ! Length 0: always equal
    s0_a = ""
    s0_b = ""
    call check_len0(s0_a, s0_b, 0)

    ! Length 1: identical, differing, high-bit unsigned
    s1_a = "a"
    s1_b = "a"
    call check_len1(s1_a, s1_b, 0)
    s1_a = "a"
    s1_b = "z"
    call check_len1(s1_a, s1_b, -1)
    call check_len1(s1_b, s1_a, 1)
    s1_a = char(200)
    s1_b = char(50)
    call check_len1(s1_a, s1_b, 1)
    call check_len1(s1_b, s1_a, -1)

    ! Length 4: identical, first-char diff, last-char diff, high-bit unsigned
    s4_a = "abcd"
    s4_b = "abcd"
    call check_len4(s4_a, s4_b, 0)
    s4_a = "abcd"
    s4_b = "zbcd"
    call check_len4(s4_a, s4_b, -1)
    call check_len4(s4_b, s4_a, 1)
    s4_a = "abca"
    s4_b = "abcz"
    call check_len4(s4_a, s4_b, -1)
    call check_len4(s4_b, s4_a, 1)
    s4_a = "ab" // char(200) // "d"
    s4_b = "ab" // char(50) // "d"
    call check_len4(s4_a, s4_b, 1)
    call check_len4(s4_b, s4_a, -1)

    ! Length 12: identical, long common prefix, last-char diff, high-bit unsigned
    s12_a = "fft_scatt_xy"
    s12_b = "fft_scatt_xy"
    call check_len12(s12_a, s12_b, 0)
    s12_a = "fft_scatt_xy"
    s12_b = "fft_scatt_yz"
    call check_len12(s12_a, s12_b, -1)
    call check_len12(s12_b, s12_a, 1)
    s12_a = "fft_scatt_xa"
    s12_b = "fft_scatt_xz"
    call check_len12(s12_a, s12_b, -1)
    call check_len12(s12_b, s12_a, 1)
    s12_a = "fft_scatt_" // char(200) // "y"
    s12_b = "fft_scatt_" // char(50) // "y"
    call check_len12(s12_a, s12_b, 1)
    call check_len12(s12_b, s12_a, -1)

    ! Length 32: identical, long common prefix, last-char diff, high-bit unsigned
    s32_a = "0123456789abcdefghijklmnopqrstuv"
    s32_b = "0123456789abcdefghijklmnopqrstuv"
    call check_len32(s32_a, s32_b, 0)
    s32_a = "0123456789abcdefghijklmnopqrs_xy"
    s32_b = "0123456789abcdefghijklmnopqrs_yz"
    call check_len32(s32_a, s32_b, -1)
    call check_len32(s32_b, s32_a, 1)
    s32_a = "0123456789abcdefghijklmnopqrstua"
    s32_b = "0123456789abcdefghijklmnopqrstuz"
    call check_len32(s32_a, s32_b, -1)
    call check_len32(s32_b, s32_a, 1)
    s32_a = "0123456789abcdefghijklmnopqrstu" // char(200)
    s32_b = "0123456789abcdefghijklmnopqrstu" // char(50)
    call check_len32(s32_a, s32_b, 1)
    call check_len32(s32_b, s32_a, -1)

    ! Array elements of fixed-length strings (e.g. clock_label(n) == label_)
    clock_label(1) = "fft_scatt_xy"
    clock_label(2) = "fft_scatt_yz"
    clock_label(3) = "fft_scatt_xz"
    clock_label(4) = "cft_1z      "
    clock_label(5) = "cft_2xy     "

    label_ = "fft_scatt_xz"
    found = 0
    do n = 1, 5
        if (clock_label(n) == label_) then
            found = n
            exit
        end if
    end do
    if (found /= 3) error stop 10

    label_ = "cft_2xy"
    found = 0
    do n = 1, 5
        if (clock_label(n) == label_) then
            found = n
            exit
        end if
    end do
    if (found /= 5) error stop 11

    label_ = "not_present "
    found = 0
    do n = 1, 5
        if (clock_label(n) == label_) then
            found = n
            exit
        end if
    end do
    if (found /= 0) error stop 12

    print *, "ok"

contains

    subroutine check_len0(a, b, expected)
        character(len=0), intent(in) :: a, b
        integer, intent(in) :: expected
        if ((a == b) .neqv. (expected == 0)) error stop 1
        if ((a /= b) .neqv. (expected /= 0)) error stop 1
        if ((a <  b) .neqv. (expected <  0)) error stop 1
        if ((a <= b) .neqv. (expected <= 0)) error stop 1
        if ((a >  b) .neqv. (expected >  0)) error stop 1
        if ((a >= b) .neqv. (expected >= 0)) error stop 1
    end subroutine check_len0

    subroutine check_len1(a, b, expected)
        character(len=1), intent(in) :: a, b
        integer, intent(in) :: expected
        if ((a == b) .neqv. (expected == 0)) error stop 2
        if ((a /= b) .neqv. (expected /= 0)) error stop 2
        if ((a <  b) .neqv. (expected <  0)) error stop 2
        if ((a <= b) .neqv. (expected <= 0)) error stop 2
        if ((a >  b) .neqv. (expected >  0)) error stop 2
        if ((a >= b) .neqv. (expected >= 0)) error stop 2
    end subroutine check_len1

    subroutine check_len4(a, b, expected)
        character(len=4), intent(in) :: a, b
        integer, intent(in) :: expected
        if ((a == b) .neqv. (expected == 0)) error stop 3
        if ((a /= b) .neqv. (expected /= 0)) error stop 3
        if ((a <  b) .neqv. (expected <  0)) error stop 3
        if ((a <= b) .neqv. (expected <= 0)) error stop 3
        if ((a >  b) .neqv. (expected >  0)) error stop 3
        if ((a >= b) .neqv. (expected >= 0)) error stop 3
    end subroutine check_len4

    subroutine check_len12(a, b, expected)
        character(len=12), intent(in) :: a, b
        integer, intent(in) :: expected
        if ((a == b) .neqv. (expected == 0)) error stop 4
        if ((a /= b) .neqv. (expected /= 0)) error stop 4
        if ((a <  b) .neqv. (expected <  0)) error stop 4
        if ((a <= b) .neqv. (expected <= 0)) error stop 4
        if ((a >  b) .neqv. (expected >  0)) error stop 4
        if ((a >= b) .neqv. (expected >= 0)) error stop 4
    end subroutine check_len12

    subroutine check_len32(a, b, expected)
        character(len=32), intent(in) :: a, b
        integer, intent(in) :: expected
        if ((a == b) .neqv. (expected == 0)) error stop 5
        if ((a /= b) .neqv. (expected /= 0)) error stop 5
        if ((a <  b) .neqv. (expected <  0)) error stop 5
        if ((a <= b) .neqv. (expected <= 0)) error stop 5
        if ((a >  b) .neqv. (expected >  0)) error stop 5
        if ((a >= b) .neqv. (expected >= 0)) error stop 5
    end subroutine check_len32

end program string_compare_equal_len_01
