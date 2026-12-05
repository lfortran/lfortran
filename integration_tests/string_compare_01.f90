program string_compare_01
    implicit none

    character(len=5) :: s5
    character(len=32) :: s32_a, s32_b
    character(len=40) :: tail_spaces, tail_lt, tail_gt, tail_hi
    character(len=10) :: base

    ! 1. Equal strings (short and long > 16 chars)
    call check_cmp("abc", "abc", 0)
    call check_cmp("abcdefghijklmnopqrstuvwxyz012345", "abcdefghijklmnopqrstuvwxyz012345", 0)

    ! 2. Strings differing at byte 0
    call check_cmp("alpha", "beta", -1)
    call check_cmp("zebra", "apple", 1)
    call check_cmp("a", "b", -1)
    call check_cmp("z", "a", 1)
    call check_cmp("a", "a", 0)

    ! 3. Strings differing after long equal prefix (> 16 chars)
    s32_a = "0123456789abcdefghijklmnopqr_a_x"
    s32_b = "0123456789abcdefghijklmnopqr_b_x"
    call check_cmp(s32_a, s32_b, -1)
    call check_cmp(s32_b, s32_a, 1)
    call check_cmp(s32_a, s32_a, 0)

    ! 4. Different lengths with trailing blanks (> 16 trailing spaces,
    !    including lengths around 8-byte chunk boundaries)
    s5 = "hello"
    tail_spaces = "hello" ! padded with 35 trailing spaces
    call check_cmp(s5, tail_spaces, 0)
    call check_cmp(tail_spaces, s5, 0)
    call check_cmp("hello", "hello       ", 0)
    call check_cmp("hello", "hello        ", 0)
    call check_cmp("hello", "hello         ", 0)
    call check_cmp("hello                        ", "hello", 0)

    ! 5. Non-blank in tail: both < ' ' (achar(10)) and > ' ' ('!')
    tail_lt = "hello" // repeat(" ", 20) // achar(10)
    tail_gt = "hello" // repeat(" ", 20) // "!"
    call check_cmp(tail_lt, s5, -1)
    call check_cmp(s5, tail_lt, 1)
    call check_cmp(tail_gt, s5, 1)
    call check_cmp(s5, tail_gt, -1)

    ! Short tail (< 8 bytes) non-blanks
    call check_cmp("hello" // achar(10), "hello", -1)
    call check_cmp("hello", "hello" // achar(10), 1)
    call check_cmp("hello!", "hello", 1)
    call check_cmp("hello", "hello!", -1)

    ! 6. High-bit unsigned characters (achar(200) vs achar(65) and vs ' ')
    call check_cmp(achar(200) // "abc", achar(65) // "abc", 1)
    call check_cmp(achar(65) // "abc", achar(200) // "abc", -1)
    call check_cmp(achar(200), achar(65), 1)
    call check_cmp(achar(65), achar(200), -1)
    call check_cmp(repeat("x", 24) // achar(200), repeat("x", 24) // achar(65), 1)
    call check_cmp(repeat("x", 24) // achar(65), repeat("x", 24) // achar(200), -1)
    tail_hi = "hello" // repeat(" ", 18) // achar(200)
    call check_cmp(tail_hi, s5, 1)
    call check_cmp(s5, tail_hi, -1)

    ! 7. Empty strings
    call check_cmp("", "", 0)
    call check_cmp("", "   ", 0)
    call check_cmp("   ", "", 0)
    call check_cmp("", repeat(" ", 25), 0)
    call check_cmp(repeat(" ", 25), "", 0)
    call check_cmp("", "a", -1)
    call check_cmp("a", "", 1)
    call check_cmp("", achar(10), 1)
    call check_cmp(achar(10), "", -1)

    ! 8. Zero-length slices
    base = "abcdefghij"
    call check_cmp(base(3:2), "", 0)
    call check_cmp("", base(3:2), 0)
    call check_cmp(base(3:2), base(7:5), 0)
    call check_cmp(base(3:2), "     ", 0)
    call check_cmp("     ", base(3:2), 0)
    call check_cmp(base(3:2), repeat(" ", 24), 0)
    call check_cmp(base(3:2), "a", -1)
    call check_cmp("a", base(3:2), 1)
    call check_cmp(base(3:2), achar(10), 1)
    call check_cmp(achar(10), base(3:2), -1)

    print *, "ok"

contains

    subroutine check_cmp(a, b, expected)
        character(len=*), intent(in) :: a, b
        integer, intent(in) :: expected ! -1 for a < b, 0 for a == b, 1 for a > b
        logical :: eq_ok, ne_ok, lt_ok, le_ok, gt_ok, ge_ok

        eq_ok = (a == b) .eqv. (expected == 0)
        ne_ok = (a /= b) .eqv. (expected /= 0)
        lt_ok = (a <  b) .eqv. (expected <  0)
        le_ok = (a <= b) .eqv. (expected <= 0)
        gt_ok = (a >  b) .eqv. (expected >  0)
        ge_ok = (a >= b) .eqv. (expected >= 0)

        if (.not. (eq_ok .and. ne_ok .and. lt_ok .and. le_ok .and. gt_ok .and. ge_ok)) then
            error stop 1
        end if
    end subroutine check_cmp

end program string_compare_01
