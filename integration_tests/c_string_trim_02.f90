program c_string_trim_02
    implicit none
    character(:), allocatable :: a
    character(5), allocatable :: b
    character(5) :: c
    integer, allocatable :: k, m

    ! Deferred-length allocatable character: len_trim and trim
    a = "hi   "
    if (len_trim(a) /= 2) error stop 1
    c = trim(a)
    if (c /= "hi   ") error stop 2
    if (trim(a) /= "hi") error stop 3

    a = "     "
    if (len_trim(a) /= 0) error stop 4
    if (len(trim(a)) /= 0) error stop 5

    ! Fixed-length allocatable character: len_trim and trim
    allocate(b)
    b = "ab   "
    if (len_trim(b) /= 2) error stop 6
    c = trim(b)
    if (c /= "ab   ") error stop 7

    ! Other string elemental intrinsics on allocatable character
    a = "  hi "
    if (adjustl(a) /= "hi   ") error stop 8
    if (adjustr(a) /= "   hi") error stop 9
    if (index(a, "hi") /= 3) error stop 10
    if (scan(a, "ih") /= 3) error stop 11
    if (verify(a, " ") /= 3) error stop 12
    if (ichar(a) /= ichar(" ")) error stop 13
    if (.not. llt(a, "z")) error stop 14
    if (.not. lle(a, "z")) error stop 15
    if (lgt(a, "z")) error stop 16
    if (lge(a, "z")) error stop 17

    ! Allocatable integer with elemental intrinsics
    allocate(k, m)
    k = 7
    m = -3
    if (sign(k, m) /= -7) error stop 18
    if (mod(k, m) /= 1) error stop 19
end program
