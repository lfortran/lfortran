program coarrays_110
    ! co_sum, co_max and co_min of a non-contiguous array section
    implicit none
    integer :: a(5), i, j, me
    integer :: c(5)[*]
    integer :: m(3, 4)
    real :: r(6)
    me = this_image()
    if (num_images() /= 4) error stop 1

    a = [(i * 100 + me, i = 1, 5)]
    call co_sum(a(1:5:2))
    if (any(a(1:5:2) /= [410, 1210, 2010])) error stop 2
    if (a(2) /= 200 + me .or. a(4) /= 400 + me) error stop 3

    c = [(i * 100 + me, i = 1, 5)]
    call co_sum(c(1:5:2))
    if (any(c(1:5:2) /= [410, 1210, 2010])) error stop 4
    if (c(2) /= 200 + me .or. c(4) /= 400 + me) error stop 5

    a = [(i * 100 + me, i = 1, 5)]
    call co_max(a(5:1:-2))
    if (any(a(1:5:2) /= [104, 304, 504])) error stop 6
    if (a(2) /= 200 + me .or. a(4) /= 400 + me) error stop 7

    a = [(i * 100 + me, i = 1, 5)]
    call co_min(a(2:4:2))
    if (any(a(2:4:2) /= [201, 401])) error stop 8
    if (a(1) /= 100 + me .or. a(3) /= 300 + me .or. a(5) /= 500 + me) error stop 9

    do j = 1, 4
        do i = 1, 3
            m(i, j) = i * 10 + j + 100 * me
        end do
    end do
    call co_sum(m(1:3:2, 2:4:2))
    do j = 2, 4, 2
        do i = 1, 3, 2
            if (m(i, j) /= 4 * (i * 10 + j) + 1000) error stop 10
        end do
    end do
    if (m(2, 2) /= 22 + 100 * me) error stop 11

    r = [(real(i) * me, i = 1, 6)]
    call co_sum(r(2:6:2))
    if (any(r(2:6:2) /= [20.0, 40.0, 60.0])) error stop 12
    if (r(1) /= real(me) .or. r(3) /= 3.0 * me) error stop 13
    print *, "ok"
end program
