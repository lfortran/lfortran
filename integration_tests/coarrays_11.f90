program coarrays_11
    character(3) :: s = "abc"

    if (this_image() == num_images()) s = "xyz"

    call co_max(s)

    if (s /= "xyz") error stop
end program coarrays_11
