program coarrays_22
    implicit none

    integer :: x[*]
    integer :: n

    n = num_images()
    if (this_image() == 1) then
        x = 42
        sync images(n)
    else if (this_image() == n) then
        sync images([1, n])
        if (x[1] /= 42) error stop
    end if
end program coarrays_22