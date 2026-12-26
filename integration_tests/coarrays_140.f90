! The bounds of an array coarray that do not fit in 4 bytes (issue #12449)
program coarrays_140
    implicit none
    real, allocatable :: x(:, :)[:]
    real, allocatable :: y(:)[:]
    allocate(x(3000000000_8:3000000002_8, 4000000000_8:4000000003_8)[*])
    if (any(lbound(x, kind=8) /= [3000000000_8, 4000000000_8])) error stop 1
    if (any(ubound(x, kind=8) /= [3000000002_8, 4000000003_8])) error stop 2
    if (any(shape(x, kind=8) /= [3_8, 4_8])) error stop 3
    if (size(x, kind=8) /= 12_8) error stop 4
    x(3000000001_8, 4000000002_8) = real(this_image())
    sync all
    if (x(3000000001_8, 4000000002_8)[1] /= 1.0) error stop 5
    if (x(3000000001_8, 4000000002_8)[num_images()] /= real(num_images())) error stop 8
    deallocate(x)
    ! only the lower bound is large, and a negative one
    allocate(y(-5000000000_8:-4999999998_8)[*])
    if (lbound(y, 1, kind=8) /= -5000000000_8) error stop 6
    if (ubound(y, 1, kind=8) /= -4999999998_8) error stop 7
    deallocate(y)
    sync all
    if (this_image() == 1) print *, "ok"
end program
