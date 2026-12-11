program coarrays_62
    ! Branches that stay inside a `change team` construct are allowed.
    use iso_fortran_env, only: team_type
    implicit none
    type(team_type) :: t
    integer :: i, n
    n = 0
    form team (1, t)
    change team (t)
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
    end team
    if (n /= 4) error stop
    print *, "ok"
end program
