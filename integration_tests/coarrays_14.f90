program coarrays_14
    ! Works with any number of images. The result goes to image 2, or to
    ! image 1 when there is only one image.
    integer :: x, root

    x = this_image()
    root = min(2, num_images())

    call co_max(x, result_image=root)

    if (this_image() == root) then
        if (x /= num_images()) error stop
    end if
end program coarrays_14
