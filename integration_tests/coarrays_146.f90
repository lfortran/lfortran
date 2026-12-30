! EVENT POST on an event component of a derived-type coarray
program coarrays_146
    use iso_fortran_env, only: event_type
    implicit none
    type :: my_type
        integer :: n = 7
        type(event_type) :: ev
        type(event_type) :: evts(4)
    end type
    type(my_type) :: x[*]
    type(my_type) :: foo(2)[*]
    integer :: stat, i
    character(len=64) :: msg

    ! A scalar component of a scalar coarray
    event post(x%ev)
    event wait(x%ev)

    ! An element of an array component of an element of an array coarray
    event post(foo(2)%evts(3))
    event wait(foo(2)%evts(3))

    ! Subscripts that are not constants, and the specifiers of EVENT POST
    i = 2
    stat = -1
    msg = ""
    event post(foo(i)%evts(i + 1))
    event post(foo(i)%evts(i + 1), stat=stat, errmsg=msg)
    if (stat /= 0) error stop
    event wait(foo(2)%evts(3), until_count=2)

    ! The other components are unchanged
    if (x%n /= 7) error stop
    if (any(foo%n /= 7)) error stop

    print *, "ok"
end program
