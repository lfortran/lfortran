program char4_assign_01
    implicit none
    integer, parameter :: ascii = selected_char_kind('ASCII')
    integer, parameter :: ucs4  = selected_char_kind('ISO_10646')

    character(len=3) :: d3
    character(kind=ascii, len=2) :: a2
    character(kind=ascii, len=3) :: a3
    character(kind=ascii, len=5) :: a5
    character(kind=ucs4,  len=2) :: u2
    character(kind=ucs4,  len=3) :: u3
    character(kind=ucs4,  len=5) :: u5
    character(kind=ascii, len=:), allocatable :: a_alloc
    character(kind=ucs4,  len=:), allocatable :: u_alloc
    character(kind=1, len=1) :: c1
    character(kind=4, len=1) :: c4

    ! 1. Fixed-length same size: default character (kind=1) <-> kind=4
    d3 = 'abc'
    u3 = d3
    if (ichar(u3(1:1)) /= 97 .or. ichar(u3(2:2)) /= 98 .or. ichar(u3(3:3)) /= 99) error stop 1

    u3 = ucs4_'xyz'
    d3 = u3
    if (iachar(d3(1:1)) /= 120 .or. iachar(d3(2:2)) /= 121 .or. iachar(d3(3:3)) /= 122) error stop 2

    ! 2. Fixed-length padding (target longer than source)
    a3 = ascii_'abc'
    u5 = a3
    if (ichar(u5(1:1)) /= 97 .or. ichar(u5(2:2)) /= 98 .or. ichar(u5(3:3)) /= 99 .or. &
        ichar(u5(4:4)) /= 32 .or. ichar(u5(5:5)) /= 32) error stop 3

    u3 = ucs4_'def'
    a5 = u3
    if (iachar(a5(1:1)) /= 100 .or. iachar(a5(2:2)) /= 101 .or. iachar(a5(3:3)) /= 102 .or. &
        iachar(a5(4:4)) /= 32  .or. iachar(a5(5:5)) /= 32) error stop 4

    ! 3. Fixed-length truncation (target shorter than source)
    a5 = ascii_'hello'
    u2 = a5
    if (ichar(u2(1:1)) /= 104 .or. ichar(u2(2:2)) /= 101) error stop 5

    u5 = ucs4_'world'
    a2 = u5
    if (iachar(a2(1:1)) /= 119 .or. iachar(a2(2:2)) /= 111) error stop 6

    ! 4. Deferred-length allocatable: unallocated, grow, shrink, allocatable-to-allocatable
    a_alloc = u3
    if (.not. allocated(a_alloc)) error stop 7
    if (len(a_alloc) /= 3) error stop 8
    if (iachar(a_alloc(1:1)) /= 100 .or. iachar(a_alloc(2:2)) /= 101 .or. iachar(a_alloc(3:3)) /= 102) error stop 9

    a_alloc = u5
    if (len(a_alloc) /= 5) error stop 10
    if (iachar(a_alloc(1:1)) /= 119 .or. iachar(a_alloc(5:5)) /= 100) error stop 11

    a_alloc = u2
    if (len(a_alloc) /= 2) error stop 12
    if (iachar(a_alloc(1:1)) /= 104 .or. iachar(a_alloc(2:2)) /= 101) error stop 13

    u_alloc = a3
    if (.not. allocated(u_alloc)) error stop 14
    if (len(u_alloc) /= 3) error stop 15
    if (ichar(u_alloc(1:1)) /= 97 .or. ichar(u_alloc(2:2)) /= 98 .or. ichar(u_alloc(3:3)) /= 99) error stop 16

    u_alloc = a5
    if (len(u_alloc) /= 5) error stop 17
    if (ichar(u_alloc(1:1)) /= 104 .or. ichar(u_alloc(5:5)) /= 111) error stop 18

    u_alloc = a_alloc
    if (len(u_alloc) /= 2) error stop 19
    if (ichar(u_alloc(1:1)) /= 104 .or. ichar(u_alloc(2:2)) /= 101) error stop 20

    ! 5. Literal constants across kinds (fixed-length and deferred-length)
    u5 = 'hi'
    if (ichar(u5(1:1)) /= 104 .or. ichar(u5(2:2)) /= 105 .or. &
        ichar(u5(3:3)) /= 32  .or. ichar(u5(5:5)) /= 32) error stop 21

    u2 = 'hello'
    if (ichar(u2(1:1)) /= 104 .or. ichar(u2(2:2)) /= 101) error stop 22

    a5 = ucs4_'hi'
    if (iachar(a5(1:1)) /= 104 .or. iachar(a5(2:2)) /= 105 .or. &
        iachar(a5(3:3)) /= 32  .or. iachar(a5(5:5)) /= 32) error stop 23

    a2 = ucs4_'hello'
    if (iachar(a2(1:1)) /= 104 .or. iachar(a2(2:2)) /= 101) error stop 24

    u_alloc = 'xyz'
    if (len(u_alloc) /= 3) error stop 25
    if (ichar(u_alloc(1:1)) /= 120 .or. ichar(u_alloc(2:2)) /= 121 .or. ichar(u_alloc(3:3)) /= 122) error stop 26

    a_alloc = ucs4_'uvw'
    if (len(a_alloc) /= 3) error stop 27
    if (iachar(a_alloc(1:1)) /= 117 .or. iachar(a_alloc(2:2)) /= 118 .or. iachar(a_alloc(3:3)) /= 119) error stop 28

    ! 6. Empty strings
    u3 = ''
    if (ichar(u3(1:1)) /= 32 .or. ichar(u3(2:2)) /= 32 .or. ichar(u3(3:3)) /= 32) error stop 29

    a3 = ucs4_''
    if (iachar(a3(1:1)) /= 32 .or. iachar(a3(2:2)) /= 32 .or. iachar(a3(3:3)) /= 32) error stop 30

    u_alloc = ''
    if (len(u_alloc) /= 0) error stop 31

    a_alloc = ucs4_''
    if (len(a_alloc) /= 0) error stop 32

    ! 7. Substring assignments across kinds
    u5 = ucs4_'12345'
    a3 = ascii_'ABC'
    u5(2:4) = a3
    if (ichar(u5(1:1)) /= 49 .or. ichar(u5(2:2)) /= 65 .or. ichar(u5(3:3)) /= 66 .or. &
        ichar(u5(4:4)) /= 67 .or. ichar(u5(5:5)) /= 53) error stop 33

    a5 = ascii_'12345'
    u3 = ucs4_'XYZ'
    a5(2:4) = u3
    if (iachar(a5(1:1)) /= 49 .or. iachar(a5(2:2)) /= 88 .or. iachar(a5(3:3)) /= 89 .or. &
        iachar(a5(4:4)) /= 90 .or. iachar(a5(5:5)) /= 53) error stop 34

    ! 8. Extended code point (0..255, unsigned zero-extension)
    c1 = char(233, kind=1)
    c4 = c1
    if (ichar(c4) /= 233) error stop 35

    c4 = char(233, kind=4)
    c1 = c4
    if (ichar(c1) /= 233) error stop 36

    print *, "ok"
end program char4_assign_01
