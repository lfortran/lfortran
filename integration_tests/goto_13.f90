program goto_13
    ! A labeled END DO of a DO WHILE loop is a branch target: branching to it
    ! ends the current iteration and evaluates the condition again.
    implicit none
    integer :: i, j, n

    n = 0
    i = 0
    do while (i < 5)
        i = i + 1
        if (i > 1) then
            if (i == 3) goto 100
        end if
        n = n + i
100 end do
    if (i /= 5) error stop 1
    if (n /= 12) error stop 2

    ! Nested loops, `enddo` spelled as one word, a construct name
    n = 0
    i = 0
    outer: do while (i < 3)
        i = i + 1
        j = 0
        do while (j < 4)
            j = j + 1
            if (j == i) goto 200
            if (j == 4) goto 300
            n = n + 1
200     enddo
300 end do outer
    if (i /= 3) error stop 3
    if (n /= 6) error stop 4
end program goto_13
