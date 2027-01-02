program coarrays_13
    character(3) :: s = "xyz"

    if (this_image() == num_images()) s = "abc"

    call co_min(s)

    if (s /= "abc") error stop
end program coarrays_13
