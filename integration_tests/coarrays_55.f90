program coarrays_55
    use, intrinsic :: iso_fortran_env, only: team_type, initial_team, current_team
    implicit none
    type(team_type) :: w, c
    w = get_team(initial_team)
    c = get_team()
    sync team (w)
    c = get_team(current_team)
    sync team (c)
    sync team (get_team())
    print *, "ok"
end program
