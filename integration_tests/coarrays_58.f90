program coarrays_58
    implicit none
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

    sync all
end program
