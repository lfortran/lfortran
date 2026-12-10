program string_trim_assign_01
    implicit none

    type :: holder_t
        character(len=12) :: fixed
        character(len=:), allocatable :: dyn
    end type

    character(len=12) :: dst
    character(len=20) :: long_src
    character(len=6) :: short_src
    character(len=12) :: eq_src
    character(len=8) :: spaces_src
    character(len=12) :: arr(3)
    character(len=:), allocatable :: alloc_src
    character(len=:), allocatable :: dyn
    type(holder_t) :: h

    ! 1. Fixed-length destination: shorter, equal, longer/truncated, empty, all-spaces, nested trim
    short_src = "hi    "
    dst = trim(short_src)
    if (len(dst) /= 12) error stop 1
    if (dst /= "hi          ") error stop 2
    if (len_trim(dst) /= 2) error stop 3

    eq_src = "abcdefghijkl"
    dst = trim(eq_src)
    if (dst /= "abcdefghijkl") error stop 4

    long_src = "abcdefghijklmnop    "
    dst = trim(long_src)
    if (dst /= "abcdefghijkl") error stop 5

    dst = "nonempty    "
    dst = trim("")
    if (dst /= "            ") error stop 6
    if (len_trim(dst) /= 0) error stop 7

    spaces_src = "        "
    dst = "nonempty    "
    dst = trim(spaces_src)
    if (dst /= "            ") error stop 8

    dst = trim(trim(short_src))
    if (dst /= "hi          ") error stop 9

    ! 2. Assumed-length dummy argument
    dst = "xxxxxxxxxxxx"
    call assign_assumed(dst, short_src)
    if (dst /= "hi          ") error stop 10

    call assign_assumed(dst, long_src)
    if (dst /= "abcdefghijkl") error stop 11

    call assign_assumed(dst, spaces_src)
    if (dst /= "            ") error stop 12

    ! 3. String section target
    dst = "0123456789ab"
    dst(2:6) = trim(short_src)
    if (dst /= "0hi   6789ab") error stop 13

    dst = "0123456789ab"
    dst(2:6) = trim(long_src)
    if (dst /= "0abcde6789ab") error stop 14

    dst = "0123456789ab"
    dst(2:6) = trim(spaces_src)
    if (dst /= "0     6789ab") error stop 15

    ! 4. Self-assignment and overlapping string sections
    dst = "hello       "
    dst = trim(dst)
    if (dst /= "hello       ") error stop 16

    dst = "abcdefgh    "
    dst(1:4) = trim(dst(3:8))
    if (dst /= "cdefefgh    ") error stop 17

    dst = "abcdefgh    "
    dst(3:6) = trim(dst(1:5))
    if (dst /= "ababcdgh    ") error stop 18

    ! 5. Allocatable deferred-length source assigned to fixed-length target
    alloc_src = "xyz   "
    dst = trim(alloc_src)
    if (dst /= "xyz         ") error stop 19

    alloc_src = "0123456789abcdef   "
    dst = trim(alloc_src)
    if (dst /= "0123456789ab") error stop 20

    alloc_src = "    "
    dst = trim(alloc_src)
    if (dst /= "            ") error stop 21

    ! 6. Array of fixed-length strings
    arr = trim(short_src)
    if (arr(1) /= "hi          ") error stop 22
    if (arr(2) /= "hi          ") error stop 23
    if (arr(3) /= "hi          ") error stop 24

    ! 7. Derived-type components: fixed-length vs deferred-length allocatable
    h%fixed = trim(short_src)
    if (h%fixed /= "hi          ") error stop 25

    h%dyn = trim(short_src)
    if (len(h%dyn) /= 2) error stop 26
    if (h%dyn /= "hi") error stop 27

    ! 8. Deferred-length allocatable target MUST NOT strip trim
    dyn = trim(short_src)
    if (len(dyn) /= 2) error stop 28
    if (dyn /= "hi") error stop 29

    dyn = trim(spaces_src)
    if (len(dyn) /= 0) error stop 30

    dyn = trim(long_src)
    if (len(dyn) /= 16) error stop 31
    if (dyn /= "abcdefghijklmnop") error stop 32

    print *, "ok"

contains

    subroutine assign_assumed(out_s, in_s)
        character(len=*), intent(out) :: out_s
        character(len=*), intent(in) :: in_s
        out_s = trim(in_s)
    end subroutine

end program
