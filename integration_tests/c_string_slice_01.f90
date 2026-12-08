program c_string_slice_01
    implicit none

    character(10) :: s, t
    character(5) :: s5
    character(3) :: s3
    character(:), allocatable :: a
    integer :: i, j, n, calls

    s = "hello     "

    ! Basic 1-based inclusive substring slices
    s5 = s(1:5)
    if (s5 /= "hello") error stop 1

    t = s(1:5)
    if (t /= "hello     ") error stop 2

    s3 = s(2:4)
    if (s3 /= "ell") error stop 3

    a = s(1:1)
    if (len(a) /= 1) error stop 4
    if (a /= "h") error stop 5

    ! Omitted bounds
    a = s(:5)
    if (len(a) /= 5) error stop 6
    if (a /= "hello") error stop 7

    a = s(2:)
    if (len(a) /= 9) error stop 8
    if (a /= "ello     ") error stop 9

    a = s(:)
    if (len(a) /= 10) error stop 10
    if (a /= "hello     ") error stop 11

    ! Runtime bounds
    i = 2
    j = 5
    a = s(i:j)
    if (len(a) /= 4) error stop 12
    if (a /= "ello") error stop 13

    ! Empty slices (start > end, end <= 0)
    i = 5
    j = 3
    a = s(i:j)
    if (len(a) /= 0) error stop 14
    if (a /= "") error stop 15

    i = 1
    j = 0
    a = s(i:j)
    if (len(a) /= 0) error stop 16
    if (a /= "") error stop 17

    ! len_trim (exercises _lfortran_str_item_alloc via StringItem)
    n = len_trim(s)
    if (n /= 5) error stop 18

    s = "          "
    if (len_trim(s) /= 0) error stop 19

    s5 = "abcde"
    if (len_trim(s5) /= 5) error stop 20

    if (len_trim("") /= 0) error stop 21

    ! Assumed-length dummy argument
    call check_assumed("abcdef    ")

    ! Single evaluation of string expression in len_trim (StringItem)
    calls = 0
    if (len_trim(get_str()) /= 5) error stop 25
    if (calls /= 1) error stop 26

    print *, "ok"
contains

    subroutine check_assumed(str)
        character(*), intent(in) :: str
        character(:), allocatable :: sub
        if (len_trim(str) /= 6) error stop 22
        sub = str(2:5)
        if (len(sub) /= 4) error stop 23
        if (sub /= "bcde") error stop 24
    end subroutine

    function get_str() result(res)
        character(10) :: res
        calls = calls + 1
        res = "hello     "
    end function

end program
