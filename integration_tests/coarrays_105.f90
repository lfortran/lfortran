! EVENT_QUERY on scalar and array coarrays of event_type
program coarrays_105
    use iso_fortran_env, only: event_type
    implicit none
    type(event_type) :: ev[*]
    type(event_type) :: evs(3)[*]
    integer :: me, n, c, stat
    integer(8) :: c8, stat8
    integer(2) :: stat2

    me = this_image()
    n = num_images()

    ! A new event variable has a count of zero
    c = -1
    call event_query(ev, c)
    if (c /= 0) error stop

    ! Each post on the executing image increments the count
    event post(ev)
    event post(ev)
    c = -1
    call event_query(ev, c)
    if (c /= 2) error stop

    ! An integer(8) count, a STAT argument and keyword arguments
    c8 = -1
    stat = -1
    call event_query(ev, c8, stat)
    if (c8 /= 2 .or. stat /= 0) error stop
    c = -1
    stat = -1
    call event_query(count=c, stat=stat, event=ev)
    if (c /= 2 .or. stat /= 0) error stop

    ! A STAT of a kind other than default integer
    c = -1
    stat2 = -1
    call event_query(ev, c, stat2)
    if (c /= 2 .or. stat2 /= 0) error stop
    c8 = -1
    stat8 = -1
    call event_query(ev, c8, stat8)
    if (c8 /= 2 .or. stat8 /= 0) error stop

    ! EVENT WAIT decrements the count by its UNTIL_COUNT
    event wait(ev, until_count=2)
    call event_query(ev, c)
    if (c /= 0) error stop

    ! An element of an array coarray, whose neighbours are left unchanged
    event post(evs(2))
    call event_query(evs(2), c)
    if (c /= 1) error stop
    call event_query(evs(1), c)
    if (c /= 0) error stop
    call event_query(evs(3), c)
    if (c /= 0) error stop
    event wait(evs(2))

    ! Every image posts to image 1, which polls the count until all have
    sync all
    event post(evs(3)[1])
    if (me == 1) then
        c = 0
        do while (c < n)
            call event_query(evs(3), c)
        end do
        if (c /= n) error stop
        event wait(evs(3), until_count=n)
        call event_query(evs(3), c)
        if (c /= 0) error stop
    end if

    sync all
    if (me == 1) print *, "ok"
end program
