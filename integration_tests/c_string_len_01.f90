program c_string_len_01
    implicit none
    character(5) :: s
    character(5) :: s_init = "abc"
    character(0) :: s_zero
    character(-3) :: s_neg
    character(4) :: arr(2)
    character(len=:), allocatable :: d
    integer(8) :: k8
    integer :: i, j, calls

    ! Unassigned compile-time fixed-length locals (including zero and negative)
    if (len(s) /= 5) error stop 1
    k8 = len(s, kind=8)
    if (k8 /= 5_8) error stop 2
    if (len(s_zero) /= 0) error stop 3
    if (len(s_neg) /= 0) error stop 4
    if (len(arr) /= 4) error stop 5

    ! Initialized fixed-length local with shorter literal
    if (len(s_init) /= 5) error stop 6

    ! Runtime-length locals (positive and zero)
    call check_runtime_len(7, 7)
    call check_runtime_len(0, 0)

    ! Runtime substring length expressions (positive and negative clamped to 0)
    s = "abcde"
    i = 2
    j = 4
    if (len(s(i:j)) /= 3) error stop 7
    i = 4
    j = 2
    if (len(s(i:j)) /= 0) error stop 8

    ! Single evaluation of non-constant length expression
    calls = 0
    if (len(s(1:inc(4))) /= 4) error stop 12
    if (calls /= 1) error stop 13
    calls = 0
    if (len(s(4:inc(2))) /= 0) error stop 14
    if (calls /= 1) error stop 15

    ! Assumed-length dummy argument
    call check_assumed("abcd", 4)
    call check_assumed("", 0)
    s = "ab"
    call check_assumed(s, 5)

    ! Deferred-length allocatable character
    d = "hello"
    if (len(d) /= 5) error stop 9
    k8 = len(d, kind=8)
    if (k8 /= 5_8) error stop 10
    d = ""
    if (len(d) /= 0) error stop 11

    print *, "ok"
contains
    subroutine check_runtime_len(n, expected)
        integer, intent(in) :: n, expected
        character(len=n) :: t
        integer(8) :: l8
        if (len(t) /= expected) error stop 20
        l8 = len(t, kind=8)
        if (l8 /= int(expected, 8)) error stop 21
        if (n > 0) then
            t = "ab"
            if (len(t) /= expected) error stop 22
        end if
    end subroutine

    subroutine check_assumed(a, expected)
        character(len=*), intent(in) :: a
        integer, intent(in) :: expected
        integer(8) :: l8
        if (len(a) /= expected) error stop 30
        l8 = len(a, kind=8)
        if (l8 /= int(expected, 8)) error stop 31
    end subroutine

    integer function inc(val)
        integer, intent(in) :: val
        calls = calls + 1
        inc = val
    end function
end program
