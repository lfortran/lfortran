program coarrays_58
    use iso_fortran_env, only: team_type
    implicit none
    type(team_type) :: t
    integer :: a[*]
    integer :: b[2,*]
    integer :: c(1), d(2)
    integer :: me

    me = this_image()
    a = me
    b = me

    ! this_image(coarray)
    c = this_image(a)
    if (c(1) /= me) error stop 1
    d = this_image(b)
    if (d(1) /= mod(me - 1, 2) + 1) error stop 2
    if (d(2) /= (me - 1) / 2 + 1) error stop 3

    ! this_image(coarray, dim)
    if (this_image(a, 1) /= me) error stop 4
    if (this_image(b, 1) /= d(1)) error stop 5
    if (this_image(b, 2) /= d(2)) error stop 6
    ! dim of a non-default kind
    if (this_image(b, 2_8) /= d(2)) error stop 7

    ! with a team, positional and keyword arguments in any order
    t = get_team()
    if (this_image(a, 1, t) /= me) error stop 8
    if (this_image(b, 2, t) /= d(2)) error stop 9
    if (this_image(team=t, coarray=b, dim=1) /= d(1)) error stop 10
    if (this_image(coarray=b, team=t, dim=2) /= d(2)) error stop 11
    if (this_image(coarray=b, dim=1, team=t) /= d(1)) error stop 12
    if (this_image(dim=2, coarray=b) /= d(2)) error stop 13
    if (any(this_image(b, t) /= d)) error stop 14
    if (any(this_image(coarray=b, team=t) /= d)) error stop 15
    if (any(this_image(team=t, coarray=b) /= d)) error stop 16

    sync all
end program
