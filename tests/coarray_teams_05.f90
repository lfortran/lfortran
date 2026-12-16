program coarray_teams_05
    ! CHANGE TEAM with a coarray association list: `b` is an alias of `a`
    ! with cobounds [2,*], and `z` an alias of the allocatable coarray `y`
    ! with cobounds [*], while the construct runs.
    use iso_fortran_env, only: team_type
    implicit none

    type(team_type) :: team
    integer :: a[*]
    integer, allocatable :: y[:,:]

    allocate(y[2,*])
    form team (1, team)
    change team (team, b[2,*] => a, z[*] => y)
        b = b[1,1]
        z = z[1]
    end team
end program coarray_teams_05
