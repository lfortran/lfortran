program coarray_event_10
    use iso_fortran_env, only: event_type
    implicit none
    type(event_type) :: ev[*]
    integer :: c
    integer(1) :: s
    ! the stat argument of event_query has a decimal exponent range below four
    call event_query(ev, c, s)
end program
