program coarrays_10
    ! Works with any number of images. The result goes to image 2, or to
    ! image 1 when there is only one image.
    integer :: x, n, root

    x = this_image()
    n = num_images()
    root = min(2, n)

    call co_sum(x, result_image=root)

    if (this_image() == root) then
        if (x /= n*(n + 1)/2) error stop
    end if

end program coarrays_10
