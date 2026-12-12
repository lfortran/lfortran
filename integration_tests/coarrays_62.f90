program coarrays_62
    ! Branches that stay inside a `change team` construct are allowed, and
    ! so are a branch to the `change team` statement from outside it and a
    ! branch to the `end team` statement from inside it.
    use iso_fortran_env, only: team_type
    implicit none
    type(team_type) :: t
    integer :: i, n
    n = 0
    form team (1, t)
    go to 10  ! permitted by F23/019
    error stop 1
10  change team (t)
        do i = 1, 5
            if (i == 2) cycle
            if (i == 4) exit
            n = n + i
        end do
        go to 20
        n = -100
20      continue
        inner: block
            if (n == 4) exit inner
            n = -200
        end block inner
        go to 30  ! permitted by F23/019
        error stop 4
30  end team
    if (n /= 4) error stop 2
    foo: change team (t)
        do i = 1, 5
            if (i == 3) exit foo  ! permitted by F2023 11.1.12
            n = n + 1
        end do
        n = -300
    end team foo
    if (n /= 6) error stop 3
    bar: change team (t)
        exit bar  ! permitted by F2023 11.1.12
        n = -400
    end team bar
    if (n /= 6) error stop 5
    print *, "ok"
end program
