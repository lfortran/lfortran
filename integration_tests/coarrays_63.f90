program coarrays_63
    ! allocate of an array coarray with a scalar SOURCE= or MOLD=
    implicit none
    integer, allocatable :: a(:)[:], b(:)[:], c(:,:)[:]
    integer :: me

    me = this_image()

    allocate(a(4)[*], source=1)
    if (size(a) /= 4) error stop "a: wrong size"
    if (any(a /= 1)) error stop "a: wrong values"

    allocate(b(3)[*], source=this_image())
    if (size(b) /= 3) error stop "b: wrong size"
    if (any(b /= me)) error stop "b: wrong values"

    allocate(c(2,3)[*], mold=1)
    if (any(shape(c) /= [2, 3])) error stop "c: wrong shape"

    print *, a(1), b(1), size(c)
end program coarrays_63
