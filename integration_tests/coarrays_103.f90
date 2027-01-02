! EVENT POST and EVENT WAIT on scalar and array coarrays of event_type
program coarrays_103
    use iso_fortran_env, only: event_type
    implicit none
    type(event_type) :: ev[*]
    type(event_type) :: evs(3)[*]
    integer :: me, n, stat
    integer(8) :: count8
    character(len=64) :: msg

    me = this_image()
    n = num_images()

    ! An event of the executing image
    event post(ev)
    event wait(ev)

    stat = -1
    event post(ev, stat=stat)
    if (stat /= 0) error stop
    stat = -1
    msg = ""
    event post(ev, stat=stat, errmsg=msg)
    if (stat /= 0) error stop
    stat = -1
    event wait(ev, until_count=2, stat=stat)
    if (stat /= 0) error stop

    ! Every other image posts to image 1, which waits for all of them
    if (me /= 1) then
        event post(ev[1])
    end if
    if (me == 1 .and. n > 1) then
        print *, "waiting for all-to-one"
        event wait(ev, until_count=n - 1)
    end if

    ! An element of an array coarray, posted around a ring of images
    event post(evs(2)[mod(me, n) + 1])
    event wait(evs(2))

    ! An integer(8) until_count
    event post(evs(3)[me])
    event post(evs(3)[me], stat=stat)
    count8 = 2
    event wait(evs(3), until_count=count8)

    ! The specifiers of EVENT WAIT may appear in any order
    event post(ev)
    event post(ev)
    stat = -1
    event wait(ev, stat=stat, until_count=2)
    if (stat /= 0) error stop
    event post(ev)
    stat = -1
    msg = ""
    event wait(ev, errmsg=msg, until_count=1, stat=stat)
    if (stat /= 0) error stop

    sync all
    if (me == 1) print *, "ok"
end program
