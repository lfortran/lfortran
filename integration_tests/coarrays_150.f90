program coarrays_150
    ! NOTIFY= in the image selector of an assignment: image 1 puts a value
    ! into image 2 and notifies it, image 2 waits for the notification.
    use iso_fortran_env, only: notify_type
    implicit none
    integer :: x[*], y[*]
    type(notify_type) :: n[*], ns(2)[*]
    if (num_images() < 2) stop
    x = 0
    y = 0
    sync all
    if (this_image() == 1) then
        x[2, notify=n] = 11
        y[2, notify=ns(2)] = 22
    end if
    if (this_image() == 2) then
        notify wait(n)
        notify wait(ns(2))
        if (x /= 11) error stop
        if (y /= 22) error stop
    end if
    sync all
    if (this_image() == 1) print *, "ok"
end program coarrays_150
