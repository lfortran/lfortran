program coarray_team_image_selector_01
    use iso_fortran_env, only: team_type
    implicit none
    integer :: x[*]
    type(team_type) :: t
    x = 0
    form team(1, t)
    change team (t)
        x[1, team=t] = 2
    end team
end program
