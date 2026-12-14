program coarrays_04
    ! Works with any number of images.
    implicit none

    integer :: me, n

    me = this_image()
    n = num_images()

    if (n < 1) error stop 1

    if (me < 1 .or. me > n) error stop 2

end program coarrays_04
