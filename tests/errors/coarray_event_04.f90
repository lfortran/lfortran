program coarray_event_04
    use iso_fortran_env, only: event_type
    implicit none
    type(event_type) :: ev[*]
    integer :: s
    ! until_count appears twice, after another specifier
    event wait(ev, stat=s, until_count=1, until_count=2)
end program
