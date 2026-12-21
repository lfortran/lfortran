program coarray_events_01
    use iso_fortran_env, only: event_type
    implicit none
    type(event_type) :: ev[*]
    type(event_type) :: evs(3)[*]
    integer :: stat
    character(len=64) :: msg

    event post(ev)
    event post(ev[2], stat=stat, errmsg=msg)
    event post(evs(2)[1])
    event wait(ev)
    event wait(evs(3), until_count=2, stat=stat)
end program
