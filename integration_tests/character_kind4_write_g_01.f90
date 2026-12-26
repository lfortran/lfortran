! G editing of character(kind=4) values: as A editing with the same width.
program character_kind4_write_g_01
    implicit none
    integer, parameter :: u = selected_char_kind("ISO_10646")
    character(kind=u, len=4) :: word, w(2)
    character(kind=u, len=2) :: greek
    character(kind=u, len=12) :: wide
    character(len=20) :: line
    integer :: unit

    word = u_"tree"
    write (line, "(g0)") word
    if (line /= "tree") error stop 1
    write (line, "(g6.1, '|')") word
    if (line /= "  tree|") error stop 2
    write (line, "(g4.1, '|')") word
    if (line /= "tree|") error stop 3
    write (line, "(g6.1e2, '|')") word
    if (line /= "  tree|") error stop 4
    write (line, "(*(g0, :, ','))") 1, word, 2, "end"
    if (line /= "1,tree,2,end") error stop 5
    w(1) = u_"ab"
    w(2) = u_"cdef"
    write (line, "(2(g0, '|'))") w
    if (line /= "ab  |cdef|") error stop 6
    write (line, "(2g5.1)") w
    if (line /= " ab   cdef") error stop 7

    ! The default kind
    write (line, "(g6.1, '|', g2.1, '|', g0, '|')") "tree", "tree", "tree"
    if (line /= "  tree|tr|tree|") error stop 8

    ! Characters that take more than one byte in UTF-8
    greek = char(945, u) // char(946, u)
    open (newunit=unit, status="scratch", encoding="UTF-8")
    write (unit, "(g0, '|', g0)") greek, word
    write (unit, *) greek, word
    rewind (unit)
    read (unit, "(a)") wide
    if (wide /= greek // u_"|tree") error stop 9
    read (unit, "(a)") wide
    if (adjustl(wide) /= greek // u_"tree") error stop 10
    close (unit)
    print "(g0, 1x, g6.1)", word, word
end program
