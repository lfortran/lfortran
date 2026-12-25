program continue_compilation_coarrays_not_coarray
    use iso_fortran_env, only: event_type, notify_type
    implicit none
    type(event_type) :: ok_e[*]
    type(notify_type) :: ok_n[*]
    type(event_type), allocatable :: ok_a[:]
    ! not coarrays (F2023 C1604 and C1612)
    type(event_type) :: e
    type(notify_type) :: n
contains
    subroutine local_var()
        type(event_type) :: le
    end subroutine
end program
