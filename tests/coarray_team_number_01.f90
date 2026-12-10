program coarray_team_number_01
    use iso_fortran_env, only: team_type
    implicit none

    type(team_type) :: team
    integer :: tn_initial, tn_current, tn_team

    tn_initial = team_number()

    form team (mod(this_image() - 1, 2) + 1, team)

    change team (team)
        tn_current = team_number()
        tn_team = team_number(team=team)
    end team

    print *, tn_initial, tn_current, tn_team
end program
