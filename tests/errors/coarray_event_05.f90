program coarray_event_05
    implicit none
    integer :: ev[*]
    integer :: c
    ! the event argument of event_query is not of type event_type
    call event_query(ev, c)
end program
