program coarray_image_queries_02
    use iso_fortran_env, only: team_type
    implicit none
    integer :: a[*], b[2,*]
    integer :: c(1), d(2)
    type(team_type) :: t
    c = this_image(a)
    d = this_image(b)
    print *, this_image(a, 1), this_image(b, 2)
    t = get_team()
    c = this_image(a, t)
    d = this_image(b, team=t)
    print *, this_image(b, 1, t)
end program
