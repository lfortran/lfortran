program coarrays_10
    integer :: x, n

    x = this_image()

    call co_sum(x, result_image=2)

    if (this_image() == 2) then
        n = num_images()
        if (x /= n * (n + 1) / 2) error stop
    end if
    
end program coarrays_10