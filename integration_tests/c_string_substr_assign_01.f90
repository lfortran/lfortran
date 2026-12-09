program c_string_substr_assign_01
    implicit none

    character(5) :: s
    character(5) :: s_init = "hello"
    character(10) :: s10
    character(:), allocatable :: a
    integer :: i, j

    ! Basic substring assignment
    s = "     "
    s(1:3) = "abc"
    if (s /= "abc  ") error stop 1

    ! Mid-string and single-character substring assignment
    s = "12345"
    s(2:4) = "XYZ"
    if (s /= "1XYZ5") error stop 2
    s(3:3) = "q"
    if (s /= "1XqZ5") error stop 3

    ! Blank padding when RHS is shorter than the slice
    s = "12345"
    s(2:5) = "ab"
    if (s /= "1ab  ") error stop 4

    ! Truncation when RHS is longer than the slice
    s = "12345"
    s(2:3) = "wxyz"
    if (s /= "1wx45") error stop 5

    ! Empty slice (left > right) is a no-op
    s = "12345"
    i = 4
    j = 2
    s(i:j) = "xyz"
    if (s /= "12345") error stop 6
    s(1:0) = "xyz"
    if (s /= "12345") error stop 7

    ! Omitted bounds
    s = "12345"
    s(:3) = "abc"
    if (s /= "abc45") error stop 8
    s(3:) = "xyz"
    if (s /= "abxyz") error stop 9
    s(:) = "hello"
    if (s /= "hello") error stop 10

    ! Overlapping self-assignment (both directions)
    s = "12345"
    s(1:3) = s(2:4)
    if (s /= "23445") error stop 11

    s = "12345"
    s(2:4) = s(1:3)
    if (s /= "11235") error stop 12

    s = "12345"
    s(2:5) = s
    if (s /= "11234") error stop 13

    ! Initialized variable (must not write to read-only literal storage)
    s_init(2:4) = "XYZ"
    if (s_init /= "hXYZo") error stop 14

    ! Deferred-length allocatable string
    a = "abcdef"
    a(2:4) = "XY"
    if (len(a) /= 6) error stop 15
    if (a /= "aXY ef") error stop 16

    ! Assumed-length intent(inout) dummy argument
    s = "12345"
    call patch_slice(s, 2, 4, "PQ")
    if (s /= "1PQ 5") error stop 17

    ! adjustl (uses StringSection assignment internally)
    s10 = "   abc"
    if (adjustl(s10) /= "abc       ") error stop 18
    if (len(adjustl(s10)) /= 10) error stop 19

    s10 = "abc   "
    if (adjustl(s10) /= "abc       ") error stop 20

    s10 = "          "
    if (adjustl(s10) /= "          ") error stop 21

    s10 = "  a b "
    if (adjustl(s10) /= "a b       ") error stop 22

    print *, "ok"
contains

    subroutine patch_slice(str, l, r, val)
        character(*), intent(inout) :: str
        integer, intent(in) :: l, r
        character(*), intent(in) :: val
        str(l:r) = val
    end subroutine

end program
