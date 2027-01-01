program intrinsics_repeat_01
    use iso_fortran_env, only: int8, int16, int32, int64
    implicit none

    integer, parameter :: ucs4 = selected_char_kind('ISO_10646')
    character(len=5), parameter :: p1 = repeat("a", 5)
    character(len=6), parameter :: p2 = repeat("ab", 3)
    character(len=0), parameter :: p0 = repeat("x", 0)

    character(len=:), allocatable :: s, empty_s, multi
    character(len=:, kind=ucs4), allocatable :: u
    character(len=10) :: fix10
    character(len=2) :: fix2
    character(len=6, kind=ucs4) :: ufix6
    integer(int8) :: n8
    integer(int16) :: n16
    integer(int32) :: n32
    integer(int64) :: n64
    integer :: i, ck

    ! Compile-time constants
    if (p1 /= "aaaaa") error stop 1
    if (p2 /= "ababab") error stop 2
    if (len(p0) /= 0) error stop 3

    ! len(string) == 0
    empty_s = ""
    n32 = 0
    s = repeat(empty_s, n32)
    if (len(s) /= 0) error stop 4
    n32 = 5
    s = repeat(empty_s, n32)
    if (len(s) /= 0) error stop 5

    ! len(string) == 1 with various ncopies (0, 1, 2, 16, 100)
    n32 = 0
    s = repeat("z", n32)
    if (len(s) /= 0) error stop 6
    n32 = 1
    s = repeat("z", n32)
    if (len(s) /= 1 .or. s /= "z") error stop 7
    n32 = 2
    s = repeat("z", n32)
    if (len(s) /= 2 .or. s /= "zz") error stop 8
    n32 = 16
    s = repeat("z", n32)
    if (len(s) /= 16 .or. s /= "zzzzzzzzzzzzzzzz") error stop 9
    n32 = 100
    s = repeat("q", n32)
    if (len(s) /= 100) error stop 10
    do i = 1, 100
        if (s(i:i) /= "q") error stop 11
    end do

    ! len(string) > 1 with doubling memcpy path (0, 1, 2, 5, 100)
    multi = "abc"
    n32 = 0
    s = repeat(multi, n32)
    if (len(s) /= 0) error stop 12
    n32 = 1
    s = repeat(multi, n32)
    if (len(s) /= 3 .or. s /= "abc") error stop 13
    n32 = 2
    s = repeat(multi, n32)
    if (len(s) /= 6 .or. s /= "abcabc") error stop 14
    n32 = 5
    s = repeat(multi, n32)
    if (len(s) /= 15 .or. s /= "abcabcabcabcabc") error stop 15
    n32 = 100
    s = repeat(multi, n32)
    if (len(s) /= 300) error stop 16
    do i = 0, 99
        if (s(3*i+1:3*i+3) /= "abc") error stop 17
    end do

    ! Integer kinds: int8, int16, int32, int64
    n8 = 4_int8
    n16 = 3_int16
    n64 = 5_int64
    s = repeat("k", n8)
    if (len(s) /= 4 .or. s /= "kkkk") error stop 18
    s = repeat("hi", n16)
    if (len(s) /= 6 .or. s /= "hihihi") error stop 19
    s = repeat("xy", n64)
    if (len(s) /= 10 .or. s /= "xyxyxyxyxy") error stop 20

    ! Runtime achar() in loop (reuses deferred-length LHS buffer)
    ck = 0
    do i = 1, 200
        s = repeat(achar(32 + mod(i, 95)), 16)
        if (len(s) /= 16) error stop 21
        if (s(1:1) /= achar(32 + mod(i, 95))) error stop 22
        if (s(16:16) /= achar(32 + mod(i, 95))) error stop 23
        ck = ck + len(s) + iachar(s(1:1))
    end do
    if (ck /= 18585) error stop 24

    ! Fixed-length LHS: exact, blank-padded, truncated
    n32 = 2
    fix10 = repeat("abc", n32)
    if (fix10 /= "abcabc    ") error stop 25
    n32 = 5
    fix10 = repeat("abc", n32)
    if (fix10 /= "abcabcabca") error stop 26
    n32 = 3
    fix2 = repeat("abcd", n32)
    if (fix2 /= "ab") error stop 27
    n32 = 0
    fix10 = repeat("abc", n32)
    if (fix10 /= "          ") error stop 28

    ! Self-aliasing on deferred-length and fixed-length LHS
    s = "ab"
    n32 = 3
    s = repeat(s, n32)
    if (len(s) /= 6 .or. s /= "ababab") error stop 29
    n32 = 2
    s = repeat(s(2:3), n32)
    if (len(s) /= 4 .or. s /= "baba") error stop 30
    fix10 = "abcdefghij"
    n32 = 3
    fix10 = repeat(fix10(1:2), n32)
    if (fix10 /= "ababab    ") error stop 31
    fix10 = "abcd123456"
    n32 = 2
    fix10(3:6) = repeat(fix10(1:4), n32)
    if (fix10 /= "ababcd3456") error stop 32

    ! Expression contexts: concat, len, procedure argument
    n32 = 3
    s = repeat("a", n32) // repeat("bc", 2)
    if (len(s) /= 7 .or. s /= "aaabcbc") error stop 33
    if (len(repeat(multi, n32)) /= 9) error stop 34
    call check_arg(repeat("mn", n32), "mnmnmn")

    ! UCS-4 (kind=4) characters
    n32 = 4
    u = repeat(ucs4_"A", n32)
    if (len(u) /= 4 .or. u /= ucs4_"AAAA") error stop 35
    n32 = 2
    ufix6 = repeat(ucs4_"XY", n32)
    if (ufix6 /= ucs4_"XYXY  ") error stop 36

    print *, "ok"
contains
    subroutine check_arg(actual, expected)
        character(len=*), intent(in) :: actual, expected
        if (actual /= expected) error stop 37
    end subroutine check_arg
end program intrinsics_repeat_01
