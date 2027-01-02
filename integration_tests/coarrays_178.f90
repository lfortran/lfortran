program coarrays_178
    ! EVENT_QUERY with a coindexed COUNT whose kind is not that of the count
    ! PRIF returns defines the variable on the selected image only.
    use iso_fortran_env, only: event_type
    implicit none
    type(event_type) :: ev[*]
    integer :: c[*], a(3)[*]
    integer(8) :: c8[*]
    integer :: me, last, i

    me = this_image()
    last = num_images()
    c = -1
    a = -1
    c8 = -1_8
    if (me == 1) then
        event post(ev)
        event post(ev)
    end if
    sync all

    if (me == 1) then
        call event_query(ev, c[last])
        call event_query(ev, c8[last])
        ! The cosubscript and the subscript are evaluated before STAT is defined.
        i = last
        call event_query(ev, a(min(i, 2))[i], i)
        if (i /= 0) error stop 1
    end if
    sync all

    if (me == last) then
        if (c /= 2) error stop 2
        if (c8 /= 2_8) error stop 3
        if (a(min(last, 2)) /= 2) error stop 4
        if (count(a == -1) /= 2) error stop 5
    else
        if (c /= -1) error stop 6
        if (c8 /= -1_8) error stop 7
        if (any(a /= -1)) error stop 8
    end if
end program coarrays_178
