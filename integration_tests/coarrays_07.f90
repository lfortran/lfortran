program coarrays_07
    integer :: x, n

    x = this_image()

    call co_sum(x)

    n = num_images()
    if (x /= n * (n + 1) / 2) error stop
end program coarrays_07