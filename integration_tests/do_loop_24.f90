program do_loop_24
    ! DO <label> without loop control: the loop ends only by a branch.
    implicit none
    integer :: i, j, n

    i = 0
    do 10
        i = i + 1
        if (i == 5) exit
10  continue
    if (i /= 5) error stop 1

    i = 0
    n = 0
    do 20
        i = i + 1
        if (i > 10) exit
        if (mod(i, 2) == 0) cycle
        if (i == 7) go to 20
        n = n + i
20  end do
    if (n /= 1 + 3 + 5 + 9) error stop 2

    ! nested, with a counted labelled loop inside
    n = 0
    i = 0
    do 40
        i = i + 1
        do 30 j = 1, 3
            if (i == 4) go to 45
            n = n + j
30      continue
40  end do
45  continue
    if (i /= 4 .or. n /= 18) error stop 3

    ! an endless loop inside another one, left with GO TO
    n = 0
    do 60 i = 1, 3
        j = 0
        do 50
            j = j + 1
            if (j > i) go to 60
            n = n + 1
50      continue
60  continue
    if (n /= 6) error stop 4

    print *, 'ok'
end program do_loop_24
