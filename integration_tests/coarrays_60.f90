program coarrays_60
    ! Works with any number of images: a cosubscript sequence that maps to
    ! image index k gives k if that image exists and 0 otherwise.
    implicit none
    integer :: a[*]
    integer :: b(3)[2,*]
    real :: c[0:1,3:*]
    integer, allocatable :: d(:)[:,:]
    integer :: sub(2), k, n
    integer(8) :: sub8(1)

    n = num_images()

    ! corank 1
    do k = 1, n
        if (image_index(a, [k]) /= k) error stop
    end do
    if (image_index(a, [n + 1]) /= 0) error stop

    ! integer(8) cosubscripts
    sub8 = 2
    if (image_index(a, sub8) /= expect(2)) error stop
    if (image_index(a, [3_8]) /= expect(3)) error stop

    ! corank 2, cobounds [1:2, 1:*]
    if (image_index(b, [1, 1]) /= 1) error stop
    if (image_index(b, [2, 1]) /= expect(2)) error stop
    if (image_index(b, [1, 2]) /= expect(3)) error stop
    if (image_index(b, [2, 2]) /= expect(4)) error stop
    if (image_index(b, [1, 3]) /= expect(5)) error stop

    ! non-default lower cobounds, cobounds [0:1, 3:*]
    sub = [0, 3]
    if (image_index(c, sub) /= 1) error stop
    sub = [1, 4]
    if (image_index(c, sub) /= expect(4)) error stop
    if (image_index(c, [0, 5]) /= expect(5)) error stop

    ! allocatable coarray, cobounds [1:2, 1:*]
    allocate(d(3)[2,*])
    if (image_index(d, [2, 1]) /= expect(2)) error stop
    if (image_index(d, [1, 2]) /= expect(3)) error stop
    if (image_index(d, [2, 3]) /= expect(6)) error stop

    if (this_image() == 1) print *, "ok"

contains

    integer function expect(k)
        integer, intent(in) :: k
        expect = merge(k, 0, k <= n)
    end function

end program coarrays_60
