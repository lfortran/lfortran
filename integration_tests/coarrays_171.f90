program coarrays_171
    ! TEAM= in the image selector: inside a CHANGE TEAM, the cosubscripts
    ! select an image of the initial team, not of the current team.
    use iso_fortran_env, only: team_type, initial_team
    implicit none
    integer :: x[*]
    type(team_type) :: t, initial
    integer :: me, n
    me = this_image()
    n = num_images()
    x = 0
    sync all
    initial = get_team(initial_team)
    form team(1 + mod(me, 2), t)
    change team (t)
        x[n + 1 - me, team=initial] = me
    end team
    sync all
    if (x /= n + 1 - me) error stop
    sync all
    if (me == 1) print *, "ok"
end program coarrays_171
