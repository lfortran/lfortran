program coarray_event_09
    use iso_fortran_env, only: event_type
    implicit none
    type(event_type) :: ev[*]
    integer :: c, s[*]
    ! the stat argument of event_query is coindexed
    call event_query(ev, c, s[1])
end program
