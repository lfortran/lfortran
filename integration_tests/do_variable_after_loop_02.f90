program do_variable_after_loop_02
    ! The style suggestion for a DO variable that is read after the loop must
    ! not promise the value of a normal end if the loop can be left early.
    implicit none
    integer :: i, n, s, x
    character(len=3) :: str(2) = ['7  ', 'end']
    class(*), allocatable :: t
    n = 10
    s = 0

    ! A branch to the statement after the loop.
    do i = 1, 10
        if (i*i > n) go to 20
    end do
20  if (i /= 4) error stop 1

    ! From a labeled DO in a nested loop, and past a statement.
    do 40 i = 1, 5
        do while (s < 100)
            s = s + 30
            if (i == 3) go to 50
            if (s > 40) go to 40
        end do
40  continue
    s = -1
50  if (i /= 3) error stop 2
    if (s /= 120) error stop 3

    ! With the ERR= specifier.
    do i = 1, 3
        read (str(i), *, err=60) x
    end do
    error stop 4
60  if (i /= 2) error stop 5

    ! An EXIT or a branch in a BLOCK, an ASSOCIATE or a SELECT TYPE.
    do i = 1, 3
        block
            if (i == 2) exit
        end block
    end do
    if (i /= 2) error stop 6
    do i = 1, 5
        associate (j => i)
            if (j == 4) go to 70
        end associate
    end do
70  if (i /= 4) error stop 7
    allocate(t, source=1)
    do i = 1, 3
        select type (t)
        type is (integer)
            if (t == 1) exit
        end select
    end do
    if (i /= 1) error stop 8

    ! Branches that stay in the loop: it always ends normally.
    do i = 1, 3
        if (i == 2) go to 80
        s = s + 1
80      continue
    end do
    if (i /= 4) error stop 9
    do 90 i = 1, 3
        block
            if (i == 2) go to 90
            s = s + 1
        end block
90  continue
    if (i /= 4) error stop 10
end program do_variable_after_loop_02
