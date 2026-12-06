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
    sync team (foo(get_team()))
    sync team (merge(get_team(), foo(get_team()), .false.))
    print *, "ok"
contains
    function foo(t) result(r)
        use iso_fortran_env, only: team_type
        type(team_type), intent(in) :: t
        type(team_type) :: r
        sync team (t)
        r = t
    end function
end program
