program coarrays_05
    implicit none
    ! Works with any number of images: image 1 writes to the last image, then
    ! the last image writes to image 1.
    integer :: x[*]
    integer :: n
    integer :: y(2) = [20, 42]
    n = num_images()
    if (this_image() == 1) then
        x[n] = y(2)
    end if
    sync all
    if (this_image() == n .and. x /= 42) error stop
    sync all
    if (this_image() == n) then
        x[1] = y(1)
    end if
    sync all
    if (this_image() == 1 .and. x /= 20) error stop
end program coarrays_05
