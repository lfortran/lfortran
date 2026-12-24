! After the last item of an unlimited format item *(...) the format is
! processed further, up to the next data edit descriptor or colon.
program format_unlimited_end_01
    implicit none
    character(40) :: s
    character(3) :: c(2) = ["abc", "def"]
    integer :: u, none(0)

    write (s, "(*(', ', i0))") 1, 2
    if (s /= ", 1, 2,") error stop 1
    write (s, "('n', *(' <', i0, '>'))") [1, 2, 3]
    if (s /= "n <1> <2> <3> <") error stop 2
    write (s, "(*(i0, ', '))") 1, 2
    if (s /= "1, 2,") error stop 3
    write (s, "(*(i0, :, ', '))") 1, 2
    if (s /= "1, 2") error stop 4
    write (s, "(*(:, ', ', i0))") 1, 2
    if (s /= ", 1, 2") error stop 5
    write (s, "(*('[', a, i0))") c(1), 1, c(2), 2
    if (s /= "[abc1[def2[") error stop 6
    write (s, "(*('[', a, '=', i0))") c(1), 1, c(2)
    if (s /= "[abc=1[def=") error stop 7
    write (s, "(*('-', 2(i0, '.')))") 1, 2, 3
    if (s /= "-1.2.-3.") error stop 8
    write (s, "(*('-', 2(i0, '.')))") 1, 2
    if (s /= "-1.2.-") error stop 9
    write (s, "('x', *(', ', i0))") none
    if (s /= "x,") error stop 10

    ! The position after X is kept by a nonadvancing WRITE
    open (newunit=u, status="scratch", action="readwrite")
    write (u, "(a, *(1x, i0))", advance="no") "FOO", [1, 2]
    write (u, "('=>')")
    write (u, "(a, *(1x, i0))") "BAR", 1
    rewind (u)
    read (u, "(a)") s
    if (s /= "FOO 1 2 =>") error stop 11
    read (u, "(a)") s
    if (s /= "BAR 1") error stop 12
    close (u)
    print *, "ok"
end program
