program coarray_event_08
    use iso_fortran_env, only: event_type
    implicit none
    type(event_type) :: ev[*]
    integer(2) :: c
    ! the count argument of event_query has a smaller kind than default integer
    call event_query(ev, c)
end program
