program coarrays_59
    ! image_index with the `team` and `team_number` arguments
    use, intrinsic :: iso_fortran_env, only: team_type
    implicit none
    integer :: a[*]
    integer :: b[2,*]
    type(team_type) :: initial, half, teams(2)
    integer :: k, n, sibling
    integer(8) :: sibling8

    n = num_images()
    if (n /= 4) then
        print *, 'This test assumes num_images() == 4; got', n
        error stop
    end if

    initial = get_team()

    ! team: the current (initial) team, corank 1 and 2
    do k = 1, n
        if (image_index(a, [k], initial) /= k) error stop
    end do
    if (image_index(a, [n + 1], initial) /= 0) error stop
    if (image_index(b, [2, 2], initial) /= 4) error stop
    if (image_index(b, [1, 3], team=initial) /= 0) error stop
    if (image_index(coarray=b, sub=[2, 1], team=initial) /= 2) error stop

    ! team as an array element and as a function result
    teams(2) = initial
    if (image_index(a, [3], teams(2)) /= 3) error stop
    if (image_index(a, [2], get_team()) /= 2) error stop

    ! Team 1: images 1 and 3; team 2: images 2 and 4
    form team (mod(this_image() - 1, 2) + 1, half)
    sibling = 3 - (mod(this_image() - 1, 2) + 1)
    sibling8 = sibling
    change team (half)
        ! Without a team, the current team (2 images)
        if (image_index(a, [2]) /= 2) error stop
        if (image_index(a, [3]) /= 0) error stop
        ! team: an ancestor team, here the initial team (4 images)
        if (image_index(a, [3], initial) /= 3) error stop
        if (image_index(b, [2, 2], initial) /= 4) error stop
        ! team: the current team
        if (image_index(a, [2], half) /= 2) error stop
        if (image_index(a, [3], half) /= 0) error stop
        ! team_number: the sibling team (also 2 images), passed
        ! positionally and by keyword, as integer(4) and integer(8)
        if (image_index(a, [1], sibling) /= 1) error stop
        if (image_index(a, [2], team_number=sibling) /= 2) error stop
        if (image_index(a, [3], sibling) /= 0) error stop
        if (image_index(a, [2], sibling8) /= 2) error stop
        if (image_index(b, [2, 1], team_number=sibling8) /= 2) error stop
        if (image_index(b, [1, 2], sibling) /= 0) error stop
    end team

    if (this_image() == 1) print *, "ok"
end program coarrays_59
