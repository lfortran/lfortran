program get_team_02
    use iso_fortran_env
    type(team_type) :: t
    integer :: a(2) = 1
    t = get_team(a)
end program
