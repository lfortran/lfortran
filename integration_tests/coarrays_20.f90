! Works with any number of images: image 1 reads from the last one.
program coarrays_20
    integer :: a(3)[*]
    integer :: i, n

    n = num_images()

    do i = 1, 3
        a(i) = this_image() * 10 + i
    end do

    sync all

    if (this_image() == 1) then
        if (a(1)[n] /= n * 10 + 1) error stop
        if (a(2)[n] /= n * 10 + 2) error stop
        if (a(3)[n] /= n * 10 + 3) error stop
    end if
end program coarrays_20