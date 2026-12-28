! The bounds of an array coarray that do not fit in 4 bytes (issue #12449)
program coarrays_140
    implicit none
    real, allocatable :: x(:, :)[:]
    real, allocatable :: y(:)[:]
    real, allocatable :: a(:)[:]
    real :: w(3000000000_8:3000000002_8)[*]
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
    ! test large negative bounds
    allocate(y(-5000000000_8:-4999999998_8)[*])
    if (lbound(y, 1, kind=8) /= -5000000000_8) error stop 6
    if (ubound(y, 1, kind=8) /= -4999999998_8) error stop 7
    deallocate(y)
    ! large cobounds of an allocatable coarray
    allocate(a(2)[4294967296_8:*])
    if (lcobound(a, dim=1, kind=8) /= 4294967296_8) error stop 10
    if (ucobound(a, dim=1, kind=8) /= 4294967296_8 + num_images() - 1) error stop 11
    a = real(this_image())
    sync all
    if (a(1)[4294967296_8] /= 1.0) error stop 12
    if (a(2)[4294967296_8 + num_images() - 1] /= real(num_images())) error stop 13
    deallocate(a)
    ! large bounds of an explicit-shape coarray that is not allocatable
    if (lbound(w, 1, kind=8) /= 3000000000_8) error stop 14
    w(3000000001_8) = real(this_image())
    sync all
    if (w(3000000001_8)[1] /= 1.0) error stop 15
    if (w(3000000001_8)[num_images()] /= real(num_images())) error stop 16
    sync all
    if (this_image() == 1) print *, "ok"
end program
