program coarrays_07
    ! Works with any number of images: the image indices sum to n*(n+1)/2.
    integer :: x, n

    x = this_image()
    n = num_images()

    call co_sum(x)

    if (x /= n*(n + 1)/2) error stop
end program coarrays_07
