program coarrays_65
    ! form team with an array element and a component as the team variable
    use iso_fortran_env, only: team_type
    implicit none
    type :: holder
        type(team_type) :: t
    end type
    type(team_type) :: ts(2)
    type(holder) :: h
    integer :: n
    n = mod(this_image() - 1, 2) + 1
    form team (n, ts(1))
    form team (this_image(), ts(2), NEW_INDEX=1)
    change team (ts(1))
        if (num_images() /= num_images(ts(1))) error stop 1
    end team
    form team (n, h%t)
    if (this_image() == 1) print *, "ok"
end program
