program image_index_02
    use, intrinsic :: iso_fortran_env, only: team_type
    implicit none
    integer :: x[2,*]
    type(team_type) :: t
    integer :: n
    integer(8) :: n8

    t = get_team()
    n = 1
    n8 = 1
    if (image_index(x, [1, 1], t) /= 1) error stop
    if (image_index(x, [1, 1], n) /= 1) error stop
    if (image_index(x, [1, 1], team_number=n8) /= 1) error stop
end program image_index_02
