program coarrays_61
    ! TEAM_NUMBER() and TEAM_NUMBER(TEAM), lowered to prif_team_number.
    !
    ! Works with any number of images. Original images 2k-1 and 2k form
    ! team k (the last team has a single image if the image count is odd).
    ! Inside, every image then forms a team of its own, numbered by its index
    ! in the first team. Every TEAM argument names the current team or an
    ! ancestor team, as the standard requires.
    use iso_fortran_env, only: team_type, initial_team
    implicit none

    type(team_type) :: team1
    type(team_type) :: team2
    integer :: team_num
    integer :: team1_image
    integer :: team1_size
    integer(8) :: tn8

    team_num = (this_image() - 1) / 2 + 1
    team1_size = min(2, num_images() - 2 * (team_num - 1))
    if (team1_size < 1) error stop 1

    ! The result is a default integer.
    if (kind(team_number()) /= kind(0)) error stop 2

    ! The initial team has team number -1.
    if (team_number() /= -1) error stop 3
    if (team_number(get_team()) /= -1) error stop 4
    if (team_number(team=get_team(initial_team)) /= -1) error stop 5
    tn8 = team_number()
    if (tn8 /= -1_8) error stop 6

    form team (team_num, team1)

    change team (team1)

        ! The current team, without and with the TEAM argument.
        if (team_number() /= team_num) error stop 7
        if (team_number(team1) /= team_num) error stop 8
        if (team_number(team=team1) /= team_num) error stop 9
        if (team_number(get_team()) /= team_num) error stop 10

        ! The initial team is an ancestor of the current team.
        if (team_number(get_team(initial_team)) /= -1) error stop 11

        ! In an expression together with other image queries.
        if (team_number() * num_images() /= team1_size * team_num) error stop 12

        team1_image = this_image()
        form team (team1_image, team2)

        change team (team2)

            if (team_number() /= team1_image) error stop 13
            if (team_number(team2) /= team1_image) error stop 14

            ! TEAM of an ancestor team.
            if (team_number(team1) /= team_num) error stop 15
            if (team_number(team=team1) /= team_num) error stop 16
            if (team_number(get_team(initial_team)) /= -1) error stop 17

        end team

        if (team_number() /= team_num) error stop 18

    end team

    if (team_number() /= -1) error stop 19

    sync all

    if (this_image() == 1) then
        print *, "TEAM_NUMBER([TEAM]) tests passed"
    end if

end program coarrays_61
