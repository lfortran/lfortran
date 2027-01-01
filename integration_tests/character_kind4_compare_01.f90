! Comparison of character(kind=4) values: all characters count, with their full
! code points, and the shorter value is padded with blanks.
module character_kind4_compare_01_mod
    implicit none
    integer, parameter :: u = selected_char_kind("ISO_10646")
contains
    function word(i) result(r)
        integer, intent(in) :: i
        character(kind=u, len=3) :: r
        r = u_"ab" // char(iachar("a") + i, u)
    end function

    subroutine check_order(a, b)
        character(kind=u, len=*), intent(in) :: a, b
        if (a == b .or. .not. a /= b) error stop 1
        if (.not. a < b .or. .not. a <= b) error stop 2
        if (a > b .or. a >= b) error stop 3
        if (b < a .or. b <= a) error stop 4
        if (.not. b > a .or. .not. b >= a) error stop 5
        if (max(a, b) /= b .or. min(b, a) /= a) error stop 6
    end subroutine

    subroutine check_equal(a, b)
        character(kind=u, len=*), intent(in) :: a, b
        if (.not. a == b .or. a /= b) error stop 8
        if (a < b .or. a > b) error stop 9
        if (.not. a <= b .or. .not. a >= b) error stop 10
    end subroutine

    integer function selected(x)
        character(kind=u, len=*), intent(in) :: x
        select case (x)
        case (u_"abca")
            selected = 1
        case (u_"abcb")
            selected = 2
        case (u_"b":u_"bbbb")
            selected = 3
        case default
            selected = 4
        end select
    end function
end module

program character_kind4_compare_01
    use character_kind4_compare_01_mod
    implicit none
    character(kind=u, len=4) :: a, b
    character(kind=u, len=1) :: c, d
    character(kind=u, len=:), allocatable :: s
    character(kind=u, len=4) :: w(4)
    integer :: i, n(4)

    ! The last character differs
    a = u_"aaaa"
    b = u_"aaab"
    call check_order(a, b)
    if (a == b) error stop 11
    if (a == u_"aaab") error stop 12
    if (a /= u_"aaaa") error stop 13
    if (word(1) == word(2)) error stop 14
    if (.not. word(1) < word(2)) error stop 15

    ! Code points that do not fit in one byte
    c = char(64, u)
    d = char(257, u)
    call check_order(c, d)
    if (.not. c < d) error stop 16
    c = char(255, u)
    d = char(256, u)
    call check_order(c, d)
    c = char(1, u)
    d = char(65536, u)
    call check_order(c, d)
    if (.not. c < d) error stop 17
    a = u_"ab" // char(945, u) // char(946, u)
    b = u_"ab" // char(945, u) // char(947, u)
    call check_order(a, b)

    ! Blank padding
    s = u_"ab"
    a = s
    call check_equal(a, s)
    call check_equal(s, a)
    call check_equal(u_"", u_"   ")
    if (a /= u_"ab") error stop 18
    call check_order(s, u_"abc")
    call check_order(u_"ab" // char(9, u), s)
    call check_order(s, u_"ab" // char(955, u))

    w(1) = u_"0012"
    w(2) = u_"0099"
    w(3) = u_"0034"
    w(4) = u_"0099"
    if (maxval(w) /= u_"0099" .or. minval(w) /= u_"0012") error stop 19
    if (maxloc(w, 1) /= 2 .or. minloc(w, 1) /= 1) error stop 20
    if (findloc(w, u_"0034", 1) /= 3) error stop 21
    if (findloc(w, u_"0035", 1) /= 0) error stop 22
    if (count(w == u_"0099") /= 2) error stop 23
    if (any((w < u_"0034") .neqv. [.true., .false., .false., .false.])) error stop 24
    n = 0
    where (w == u_"0099") n = 1
    if (any(n /= [0, 1, 0, 1])) error stop 25

    if (selected(u_"abca") /= 1) error stop 26
    if (selected(u_"abcb ") /= 2) error stop 27
    if (selected(u_"bbba") /= 3) error stop 28
    if (selected(u_"bbbc") /= 4) error stop 29

    i = 0
    do while (word(i) /= u_"abe")
        i = i + 1
        if (i > 10) error stop 30
    end do
    if (i /= 4) error stop 31
    print *, "ok"
end program
