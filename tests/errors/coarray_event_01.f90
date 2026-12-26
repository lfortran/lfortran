program coarray_event_01
    implicit none
    integer :: ev[*]
    ! the event variable is not of type event_type
    event post(ev)
end program
