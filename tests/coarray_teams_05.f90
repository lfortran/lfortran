program coarray_teams_05
    ! CHANGE TEAM with a coarray association list: `b` is an alias of `a`
    ! with cobounds [2,*] while the construct runs.
    use iso_fortran_env, only: team_type
    implicit none

    type(team_type) :: team
    integer :: a[*]

    form team (1, team)
    change team (team, b[2,*] => a)
        b = b[1,1]
    end team
end program coarray_teams_05
