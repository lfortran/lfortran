! Works with any number of images.
program coarrays_24
    integer :: a(3)[*] = 2
    integer :: n
    n = num_images()
    if (this_image() == n) then
        if (a(1)[n] /= 2) error stop
        if (a(2)[n] /= 2) error stop
        if (a(3)[n] /= 2) error stop
    end if
end program coarrays_24