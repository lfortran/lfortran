program coarray_teams_04
    use iso_fortran_env, only: team_type
    implicit none
    type :: holder
        type(team_type) :: t
    end type
    type(team_type) :: ts(2)
    type(holder) :: h
    integer :: n, s
    n = mod(this_image() - 1, 2) + 1
    form team (n, ts(1))
    change team (ts(1))
    end team
    form team (1, h%t, new_index=1)
    form team (1, ts(2), stat=s, new_index=1)
end program
