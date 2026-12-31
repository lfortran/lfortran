program coarray_events_01
    use iso_fortran_env, only: event_type
    implicit none
    type(event_type) :: ev[*]
    type(event_type) :: evs(3)[*]
    type :: my_type
        type(event_type) :: evts(4)
    end type
    type(my_type) :: foo(2)[*]
    integer :: stat, c
    integer(8) :: c8, c8s[*]
    integer(2) :: stat2
    character(len=64) :: msg

    event post(ev)
    event post(ev[2], stat=stat, errmsg=msg)
    event post(evs(2)[1])
    event wait(ev)
    event wait(evs(3), until_count=2, stat=stat)

    call event_query(ev, c)
    call event_query(evs(2), c8, stat)
    ! An event component of an element of a derived-type coarray
    event wait(foo(2)%evts(3))
    call event_query(foo(2)%evts(3), c, stat2)
    ! A coindexed count is defined on the image it selects
    call event_query(ev, c8s[2])
end program
