program coarrays_60
    implicit none
    integer :: a[*]
    integer :: b(3)[2,*]
    real :: c[0:1,3:*]
    integer, allocatable :: d(:)[:,:]
    integer :: sub(2), k, n
    integer(8) :: sub8(1)

    n = num_images()
    if (n /= 4) then
        print *, 'This test assumes num_images() == 4; got', n
        error stop
    end if

    ! corank 1
    do k = 1, n
        if (image_index(a, [k]) /= k) error stop
    end do
    if (image_index(a, [n + 1]) /= 0) error stop

    ! integer(8) cosubscripts
    sub8 = 2
    if (image_index(a, sub8) /= 2) error stop
    if (image_index(a, [3_8]) /= 3) error stop

    ! corank 2, cobounds [1:2, 1:*]
    if (image_index(b, [1, 1]) /= 1) error stop
    if (image_index(b, [2, 1]) /= 2) error stop
    if (image_index(b, [1, 2]) /= 3) error stop
    if (image_index(b, [2, 2]) /= 4) error stop
    if (image_index(b, [1, 3]) /= 0) error stop

    ! non-default lower cobounds, cobounds [0:1, 3:*]
    sub = [0, 3]
    if (image_index(c, sub) /= 1) error stop
    sub = [1, 4]
    if (image_index(c, sub) /= 4) error stop
    if (image_index(c, [0, 5]) /= 0) error stop

    ! allocatable coarray, cobounds [1:2, 1:*]
    allocate(d(3)[2,*])
    if (image_index(d, [2, 1]) /= 2) error stop
    if (image_index(d, [1, 2]) /= 3) error stop
    if (image_index(d, [2, 3]) /= 0) error stop

    if (this_image() == 1) print *, "ok"
end program coarrays_60
