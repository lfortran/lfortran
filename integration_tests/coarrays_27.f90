! Works with any number of images.
program coarrays_27
    implicit none

    integer :: x[*] = 0

    ! The last image updates x on image 1
    if (this_image() == num_images()) then
        x[1] = 123
    end if

    sync all

    if (this_image() == 1) then
        if (x /= 123) error stop
    end if
end program coarrays_27
