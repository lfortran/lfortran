program coarray_event_02
    use iso_fortran_env, only: event_type
    implicit none
    type(event_type) :: ev[*]
    ! the event variable of event wait is coindexed
    event wait(ev[1])
end program
