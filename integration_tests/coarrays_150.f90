program coarrays_150
    ! NOTIFY= in the image selector of an assignment: every image puts a
    ! value into the next image and notifies it, then waits for the
    ! notification of the previous image.
    use iso_fortran_env, only: notify_type
    implicit none
    integer :: x[*], y[*]
    type(notify_type) :: n[*], ns(2)[*]
    integer :: me, peer, prev
    me = this_image()
    peer = mod(me, num_images()) + 1
    prev = mod(me - 2 + num_images(), num_images()) + 1
    x = 0
    y = 0
    sync all
    x[peer, notify=n] = 11 * me
    y[peer, notify=ns(2)] = 22 * me
    notify wait(n)
    if (x /= 11 * prev) error stop
    notify wait(ns(2))
    if (y /= 22 * prev) error stop
    sync all
    if (me == 1) print *, "ok"
end program coarrays_150
