program coarray_event_07
    use iso_fortran_env, only: event_type
    implicit none
    type(event_type) :: ev[*]
    integer :: c
    ! event_query is only supported with --coarray=true
    call event_query(ev, c)
end program
