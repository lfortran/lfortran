program string_compare_trim_01
    implicit none

    character(len=10) :: a, b, c, spaces
    character(len=3) :: short_a
    character(len=0) :: empty_fixed
    character(len=:), allocatable :: alloc_a, alloc_b, alloc_empty

    a = "abc"
    b = "abc   "
    c = "abd"
    spaces = "          "
    short_a = "abc"
    empty_fixed = ""

    ! Basic relational operators with trim on both sides
    if (.not. (trim(a) == trim(b))) error stop 1
    if (trim(a) /= trim(b)) error stop 2
    if (trim(a) < trim(b)) error stop 3
    if (.not. (trim(a) <= trim(b))) error stop 4
    if (trim(a) > trim(b)) error stop 5
    if (.not. (trim(a) >= trim(b))) error stop 6

    if (trim(a) == trim(c)) error stop 7
    if (.not. (trim(a) /= trim(c))) error stop 8
    if (.not. (trim(a) < trim(c))) error stop 9
    if (.not. (trim(a) <= trim(c))) error stop 10
    if (trim(a) > trim(c)) error stop 11
    if (trim(a) >= trim(c)) error stop 12

    if (.not. (trim(c) > trim(a))) error stop 13
    if (.not. (trim(c) >= trim(a))) error stop 14
    if (trim(c) < trim(a)) error stop 15
    if (trim(c) <= trim(a)) error stop 16

    ! One-sided trim and literal comparisons
    if (.not. (trim(a) == b)) error stop 17
    if (.not. (a == trim(b))) error stop 18
    if (.not. (trim(a) == "abc")) error stop 19
    if (.not. ("abc" == trim(a))) error stop 20
    if (.not. (trim(a) == short_a)) error stop 21
    if (.not. (short_a == trim(b))) error stop 22

    ! Nested trim
    if (.not. (trim(trim(a)) == trim(trim(b)))) error stop 23
    if (.not. (trim(trim(trim(a))) == "abc")) error stop 24
    if (.not. (trim(trim(a)) < trim(trim(c)))) error stop 25

    ! trim(adjustl(...))
    a = "   hello  "
    b = "hello     "
    if (.not. (trim(adjustl(a)) == trim(b))) error stop 26
    if (.not. (trim(adjustl(a)) == "hello")) error stop 27
    if (trim(a) == trim(b)) error stop 28
    if (.not. (trim(a) < trim(b))) error stop 29

    ! Empty and all-space strings
    if (.not. (trim(spaces) == "")) error stop 30
    if (.not. ("" == trim(spaces))) error stop 31
    if (.not. (trim(spaces) == trim(empty_fixed))) error stop 32
    if (trim(spaces) /= trim(empty_fixed)) error stop 33
    if (trim(spaces) < trim(empty_fixed)) error stop 34
    if (trim(spaces) > trim(empty_fixed)) error stop 35
    if (.not. (trim(spaces) <= trim(empty_fixed))) error stop 36
    if (.not. (trim(spaces) >= trim(empty_fixed))) error stop 37
    if (.not. (trim(spaces) < trim(b))) error stop 38
    if (.not. (trim(b) > trim(spaces))) error stop 39

    ! Allocatable strings
    alloc_a = "xyz   "
    alloc_b = "xyz"
    alloc_empty = "    "
    if (.not. (trim(alloc_a) == trim(alloc_b))) error stop 40
    if (trim(alloc_a) /= trim(alloc_b)) error stop 41
    if (.not. (trim(alloc_a) == "xyz")) error stop 42
    if (.not. (trim(alloc_empty) == "")) error stop 43
    if (.not. (trim(alloc_empty) == trim(spaces))) error stop 44
    alloc_empty = ""
    if (.not. (trim(alloc_empty) == trim(spaces))) error stop 45

    ! Assumed-length dummy arguments
    call check_assumed("alpha   ", "alpha", "beta ")
    call check_assumed("   ", "", "a")
    call check_assumed(alloc_a, alloc_b, "xzz")

    print *, "ok"

contains

    subroutine check_assumed(s1, s2, s3)
        character(len=*), intent(in) :: s1, s2, s3
        if (.not. (trim(s1) == trim(s2))) error stop 50
        if (trim(s1) /= trim(s2)) error stop 51
        if (.not. (trim(s1) <= trim(s2))) error stop 52
        if (.not. (trim(s1) >= trim(s2))) error stop 53
        if (.not. (trim(s1) < trim(s3))) error stop 54
        if (.not. (trim(s3) > trim(s1))) error stop 55
        if (.not. (trim(trim(s1)) == s2)) error stop 56
        if (.not. (s1 == trim(trim(s2)))) error stop 57
    end subroutine check_assumed

end program string_compare_trim_01
