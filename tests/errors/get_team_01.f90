program get_team_01
    use iso_fortran_env
    type(team_type) :: t
    t = get_team(1.0)
end program
