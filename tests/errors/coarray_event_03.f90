program coarray_event_03
    use iso_fortran_env, only: event_type
    implicit none
    type(event_type) :: ev[*]
    ! events are only supported with --coarray=true
    event post(ev)
end program
