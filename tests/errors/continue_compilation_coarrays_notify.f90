program continue_compilation_coarrays_notify
    use iso_fortran_env, only: notify_type, event_type
    implicit none
    type(event_type) :: e[*]
    type(notify_type) :: n[*], ns(2)[*], plain

    ! the variable is an event_type
    notify wait(e)
    ! the variable of EVENT WAIT is a notify_type
    event wait(n)
    ! not a coarray
    notify wait(plain)
    ! coindexed
    notify wait(n[1])
    ! not a scalar
    notify wait(ns)
    ! not a specifier of NOTIFY WAIT
    notify wait(n, count=1)
    ! until_count is not an integer
    notify wait(n, until_count=1.5)
end program
