program coarray_notify_put_01
    use iso_fortran_env, only: notify_type
    implicit none
    integer :: x[*]
    type(notify_type) :: n[*]
    x[2, notify=n] = 1
end program
