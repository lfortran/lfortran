program write_internal_leading_blank_01
    ! A record of list-directed output begins with a blank, also in an internal
    ! file and also when the only item is of type character
    implicit none
    character(12) :: line, lines(2), item
    character(:), allocatable :: text
    character(3) :: words(2)
    integer :: ios

    write(line, *) "maple"
    if (line /= " maple") error stop 1

    item = "birch"
    write(line, *) item(1:4)
    if (line /= " birc") error stop 2

    text = "oak"
    line = "????????????"
    write(line, *, iostat=ios) text // "s"
    if (ios /= 0) error stop 3
    if (line /= " oaks") error stop 4

    lines = "????????????"
    write(lines, *) "elm"
    if (lines(1) /= " elm") error stop 5

    write(lines(2), *) text
    if (lines(1) /= " elm") error stop 6
    if (lines(2) /= " oak") error stop 7

    words = ["fir", "yew"]
    write(line, *) words
    if (line /= " firyew") error stop 8

    write(line(3:9), *) "ash"
    if (line /= " f ash") error stop 9

    ! Not list-directed: no blank
    write(line, "(a)") "maple"
    if (line /= "maple") error stop 10

    ! No blank for a record without items
    line = "????????????"
    write(line, *)
    if (line /= "") error stop 11
    print *, "ok"
end program
