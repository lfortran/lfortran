! Coindexed array sections: get and put of whole arrays, sections with
! strides and scalar subscripts, and subscripts that call THIS_IMAGE().
program coarrays_91
    implicit none
    real, allocatable :: a(:,:)[:]
    real :: b(3,4), c(2,2)
    integer, allocatable :: d(:,:)[:]
    integer :: h(0:5,3,2)[*]
    integer :: e(4,3,5), v(3), w
    integer :: me, n, src, nb, i, j, k

    me = this_image()
    n = num_images()
    src = merge(1, me + 1, me == n)
    nb = merge(n, me - 1, me == 1)

    allocate(a(3,4)[*])
    do j = 1, 4
        do i = 1, 3
            a(i,j) = 100*me + 10*i + j
        end do
    end do
    sync all
    b = a(:,:)[src]
    if (any(b /= a - 100*me + 100*src)) error stop 1
    b = a(:, 1:4)[src]
    if (any(b /= a - 100*me + 100*src)) error stop 2
    if (a(2,3)[src] /= 100*src + 23) error stop 3
    c = a(1:3:2, 2:4:2)[src]
    if (any(c /= reshape([12, 32, 14, 34] + 100*src, [2, 2]))) error stop 4
    if (any(a(2, :)[src] /= [21, 22, 23, 24] + 100*src)) error stop 5
    if (size(a(3:2, :)[src]) /= 0) error stop 6
    sync all
    a(2,3)[src] = 99
    a(1:3:2, 4)[src] = [-1, -2]
    sync all
    if (a(2,3) /= 99) error stop 7
    if (a(1,4) /= -1 .or. a(3,4) /= -2 .or. a(2,4) /= 100*me + 24) error stop 8

    allocate(d(3, n)[*])
    do i = 1, n
        d(:, i) = [100*me + i, 200*me + i, 300*me + i]
    end do
    sync all
    do i = 1, n
        v = d(:, this_image())[i]
        if (any(v /= [100*i + me, 200*i + me, 300*i + me])) error stop 9
        w = d(2, this_image())[i]
        if (w /= 200*i + me) error stop 10
    end do
    sync all
    d(1, this_image())[src] = -me
    sync all
    if (d(1, nb) /= -nb) error stop 11

    h = -1
    do k = 1, 5
        do j = 1, 3
            do i = 1, 4
                e(i,j,k) = me*1000 + i*100 + j*10 + k
            end do
        end do
    end do
    sync all
    h(1:4, :, 1:2)[src] = e(:, :, 2:3)
    sync all
    do k = 1, 2
        do j = 1, 3
            do i = 1, 4
                if (h(i,j,k) /= nb*1000 + i*100 + j*10 + k + 1) error stop 12
            end do
        end do
    end do
    if (any(h(0, :, :) /= -1) .or. any(h(5, :, :) /= -1)) error stop 13
    if (me == 1) print *, "ok"
end program
