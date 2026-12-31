program coarrays_170
    ! STAT= in the image selector: it is defined as zero when the transfer
    ! succeeds, for a scalar and an array, a put and a get.
    implicit none
    integer :: x[*], a(3)[*]
    integer :: s, y, me, peer, b(3)
    me = this_image()
    peer = mod(me, num_images()) + 1
    x = 0
    a = 0
    sync all
    s = 7
    x[peer, stat=s] = 10 * me
    if (s /= 0) error stop
    s = 7
    a(:)[peer, stat=s] = [me, me + 1, me + 2]
    if (s /= 0) error stop
    sync all
    s = 7
    y = x[peer, stat=s]
    if (s /= 0) error stop
    if (y /= 10 * me) error stop
    s = 7
    b = a(:)[peer, stat=s]
    if (s /= 0) error stop
    if (any(b /= [me, me + 1, me + 2])) error stop
    sync all
    if (me == 1) print *, "ok"
end program coarrays_170
