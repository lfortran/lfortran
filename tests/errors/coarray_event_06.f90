program coarray_event_06
    use iso_fortran_env, only: event_type
    implicit none
    type(event_type) :: ev[*]
    integer :: c
    ! the event argument of event_query is coindexed
    call event_query(ev[1], c)
end program
