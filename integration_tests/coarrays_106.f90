! EVENT_QUERY on an event_type array component of a derived-type array coarray,
! and with a coindexed COUNT of kind 8
program coarrays_106
    use iso_fortran_env, only: event_type
    implicit none
    type :: my_type
        type(event_type) :: evts(4)
    end type
    type(my_type) :: foo(2)[*]
    type(event_type) :: ev[*]
    integer(8) :: cc(3)[*]
    integer :: me, n, c, stat, next, prev, i, j

    me = this_image()
    n = num_images()
    next = mod(me, n) + 1
    prev = mod(me - 2 + n, n) + 1

    ! The event components of a derived-type array coarray: a new event variable
    ! has a count of zero
    do i = 1, 2
        do j = 1, 4
            c = -1
            stat = -1
            call event_query(foo(i)%evts(j), c, stat)
            if (c /= 0 .or. stat /= 0) error stop
        end do
    end do

    ! A coindexed COUNT is defined on the image that it selects. Each image
    ! has a different count: its image index.
    do i = 1, me
        event post(ev)
    end do
    cc = -1
    sync all
    stat = -1
    call event_query(ev, cc(2)[next], stat)
    if (stat /= 0) error stop
    sync all
    if (any(cc /= [-1, prev, -1])) error stop
    event wait(ev, until_count=me)

    sync all
    if (me == 1) print *, "ok"
end program
