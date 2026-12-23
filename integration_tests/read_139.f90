program read_139
    ! Formatted READ and WRITE with A/Aw edit descriptors on numeric items
    ! (legacy Fortran 66/77 Hollerith pattern, e.g. 80-char titles in real(8) arrays).
    implicit none
    integer(1) :: i1
    integer(2) :: i2
    integer(4) :: i4
    integer(8) :: i8
    real(4) :: r4
    real(8) :: r8
    real(8) :: title(20)
    real(4) :: r4title(20)
    integer(4) :: ititle(20)
    character(len=80) :: line, out80
    character(len=16) :: buf, s
    integer :: i, u1, u2

    ! 1. real(8): w < 8, w == 8, w > 8, default A
    buf = "ABCD"
    read(buf, "(a4)") r8
    s = ""
    write(s, "(a8)") r8
    if (s(1:8) /= "ABCD    ") error stop 1
    s = ""
    write(s, "(a4)") r8
    if (s(1:4) /= "ABCD") error stop 2
    s = ""
    write(s, "(a10)") r8
    if (s(1:10) /= "  ABCD    ") error stop 3
    s = ""
    write(s, "(a)") r8
    if (s(1:8) /= "ABCD    ") error stop 4

    buf = "ABCDEFGH"
    read(buf, "(a8)") r8
    s = ""
    write(s, "(a8)") r8
    if (s(1:8) /= "ABCDEFGH") error stop 5
    s = ""
    write(s, "(a4)") r8
    if (s(1:4) /= "ABCD") error stop 6

    buf = "0123456789"
    read(buf, "(a10)") r8
    s = ""
    write(s, "(a8)") r8
    if (s(1:8) /= "23456789") error stop 7

    buf = "WXYZ1234"
    read(buf, "(a)") r8
    s = ""
    write(s, "(a)") r8
    if (s(1:8) /= "WXYZ1234") error stop 8

    ! 2. real(4): w < 4, w == 4, w > 4, default A
    buf = "AB"
    read(buf, "(a2)") r4
    s = ""
    write(s, "(a4)") r4
    if (s(1:4) /= "AB  ") error stop 9

    buf = "PQRS"
    read(buf, "(a4)") r4
    s = ""
    write(s, "(a4)") r4
    if (s(1:4) /= "PQRS") error stop 10

    buf = "123456"
    read(buf, "(a6)") r4
    s = ""
    write(s, "(a4)") r4
    if (s(1:4) /= "3456") error stop 11

    buf = "MNOP"
    read(buf, "(a)") r4
    s = ""
    write(s, "(a)") r4
    if (s(1:4) /= "MNOP") error stop 12

    ! 3. integer(4), integer(8), integer(2), integer(1)
    buf = "XY"
    read(buf, "(a2)") i4
    s = ""
    write(s, "(a4)") i4
    if (s(1:4) /= "XY  ") error stop 13

    buf = "123456"
    read(buf, "(a6)") i4
    s = ""
    write(s, "(a4)") i4
    if (s(1:4) /= "3456") error stop 14

    buf = "HIJK"
    read(buf, "(a4)") i8
    s = ""
    write(s, "(a8)") i8
    if (s(1:8) /= "HIJK    ") error stop 15

    buf = "0123456789"
    read(buf, "(a10)") i8
    s = ""
    write(s, "(a8)") i8
    if (s(1:8) /= "23456789") error stop 16

    buf = "Z"
    read(buf, "(a1)") i2
    s = ""
    write(s, "(a2)") i2
    if (s(1:2) /= "Z ") error stop 17

    buf = "ABC"
    read(buf, "(a3)") i1
    s = ""
    write(s, "(a1)") i1
    if (s(1:1) /= "C") error stop 18

    ! 4. Internal file: implied-do and whole-array (CFL3D 20a4 title pattern)
    line = "NASA CFL3D Wing-Body Test Case 1234567890 ABCDEFGHIJKLMNOPQRSTUVWXYZ !@#$%^&*()"
    title = 0.0_8
    read(line, "(20a4)") (title(i), i=1,20)
    out80 = ""
    write(out80, "(20a4)") (title(i), i=1,20)
    if (out80 /= line) error stop 19

    title = 0.0_8
    read(line, "(20a4)") title
    out80 = ""
    write(out80, "(20a4)") title
    if (out80 /= line) error stop 20

    r4title = 0.0_4
    read(line, "(20a4)") (r4title(i), i=1,20)
    out80 = ""
    write(out80, "(20a4)") (r4title(i), i=1,20)
    if (out80 /= line) error stop 21

    r4title = 0.0_4
    read(line, "(20a4)") r4title
    out80 = ""
    write(out80, "(20a4)") r4title
    if (out80 /= line) error stop 22

    ititle = 0_4
    read(line, "(20a4)") (ititle(i), i=1,20)
    out80 = ""
    write(out80, "(20a4)") (ititle(i), i=1,20)
    if (out80 /= line) error stop 23

    ititle = 0_4
    read(line, "(20a4)") ititle
    out80 = ""
    write(out80, "(20a4)") ititle
    if (out80 /= line) error stop 24

    ! 5. External scratch file round-trip
    open(newunit=u1, status="scratch")
    open(newunit=u2, status="scratch")
    write(u1, "(a)") line
    write(u1, "(a)") "AB"
    rewind(u1)

    title = 0.0_8
    read(u1, "(20a4)") (title(i), i=1,20)
    write(u2, "(20a4)") (title(i), i=1,20)
    rewind(u2)
    out80 = ""
    read(u2, "(a)") out80
    if (out80 /= line) error stop 25

    read(u1, "(a4)") r8
    s = ""
    write(s, "(a8)") r8
    if (s(1:8) /= "AB      ") error stop 26

    close(u1)
    close(u2)
    print *, "ok"
end program read_139
