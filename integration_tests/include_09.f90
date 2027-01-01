program include_09
    ! INCLUDE as the last line, without a newline, of an INCLUDE file
    implicit none
    include 'outer.inc'
    rows = 3
    include 'statements.inc'
    if (rows /= 7) error stop 1
    call sub(rows)
    if (rows /= 14) error stop 2
    print *, rows, cols
contains
    subroutine sub(rows)
        include 'outer2.inc'
        rows = 2*rows
    end subroutine
end program
