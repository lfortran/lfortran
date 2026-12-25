! The variable of an implied DO loop in an input/output list is a variable of
! the enclosing scope. It has a value after the loop also if the implicit
! typing rules declare it there. That of an array constructor is not.
program implicit_typing_32
    character(len=12) :: text
    dimension values(5)
    text = " 1 2 3 4"
    read (text, *) (values(i), i = 1, 4)
    if (i /= 5) error stop
    if (any(nint(values(1:4)) /= [(m, m = 1, 4)])) error stop
    if (i /= 5) error stop
    write (text, "(3i2)") (j, j = 7, 9)
    if (j /= 10) error stop
    if (text /= " 7 8 9") error stop
    write (text, "(6i2)") ((k, l, k = 1, 3, 2), l = 1, 1)
    if (k /= 5 .or. l /= 2) error stop
    if (text /= " 1 1 3 1") error stop
    call internal(9)
    if (n /= 4) error stop
    do 20 ii = 1, 3
        call array_constructor
20  continue
    print *, "ok"
contains
    subroutine internal(m)
        ! m is a dummy argument here, n is the variable of the host
        if (m /= 9) error stop
        n = 0
        write (text, "(3i2)") (n, n = 1, 3)
        if (n /= 4) error stop
    end subroutine

    subroutine array_constructor
        character(len=8) :: line
        write (line, "(2i2)") (last, last = 3, 4)
        if (sum([(local, local = 1, 3)]) /= 6) error stop
        if (last /= 5) error stop
    end subroutine
end program
