program coarrays_81
    ! Assignment to a coindexed array section (#19108)
    implicit none
    integer :: a(3)[*], c(4,3)[*], b(2,2), x(3,3)[*], v(2)
    integer, allocatable :: d(:)[:]
    real :: r(5)[*]
    integer :: me, dest, src
    integer, target :: t(3)[*]
    integer, pointer :: p, q(:)

    me = this_image()
    dest = mod(me, num_images()) + 1
    src = mod(me + num_images() - 2, num_images()) + 1
    allocate(d(4)[*])
    a = 0
    c = 0
    d = 0
    r = 0
    x = 0
    sync all

    a(:)[dest] = 7
    a(1:2)[dest] = 7 + me
    c(2:4:2, 3)[dest] = [10, 20]
    c(1, :)[dest] = me
    v = [5, 6]
    d(4:3:-1)[dest] = v
    d(1:1)[dest] = me * 100
    r(2:5)[dest] = 1.5
    b = reshape([1, 2, 3, 4], [2, 2])
    x(2:3, 1:2)[dest] = b * 10
    sync all

    if (any(a /= [7 + src, 7 + src, 7])) error stop 1
    if (any(c(:, 3) /= [src, 10, 0, 20])) error stop 2
    if (any(c(1, :) /= src)) error stop 3
    if (any(c(2:4, 1:2) /= 0)) error stop 4
    if (any(d /= [src * 100, 0, 6, 5])) error stop 5
    if (r(1) /= 0 .or. any(r(2:5) /= 1.5)) error stop 6
    if (any(x(2:3, 1:2) /= reshape([10, 20, 30, 40], [2, 2]))) error stop 7
    if (any(x(1, :) /= 0) .or. any(x(:, 3) /= 0)) error stop 8

    ! The value is a pointer associated with elements of the section stored
    ! into, on this image: it is evaluated before any element is stored.
    t = [1, 2, 3]
    p => t(2)
    t(:)[me] = p
    if (any(t /= [2, 2, 2])) error stop 9
    t = [1, 2, 3]
    q => t(3:1:-1)
    t(:)[me] = q
    if (any(t /= [3, 2, 1])) error stop 10
end program coarrays_81
