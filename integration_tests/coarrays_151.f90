! EVENT POST on an event component of a derived-type coarray
program coarrays_151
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
    call check_counts(1, 0)
    event wait(x%ev)

    ! An element of an array component of an element of an array coarray
    event post(foo(2)%evts(3))
    call check_counts(0, 1)
    event wait(foo(2)%evts(3))

    ! Subscripts that are not constants, and the specifiers of EVENT POST
    i = 2
    stat = -1
    msg = ""
    event post(foo(i)%evts(i + 1))
    event post(foo(i)%evts(i + 1), stat=stat, errmsg=msg)
    if (stat /= 0) error stop
    call check_counts(0, 2)
    event wait(foo(2)%evts(3), until_count=2)
    call check_counts(0, 0)

    ! The other components are unchanged
    if (x%n /= 7) error stop
    if (any(foo%n /= 7)) error stop

    print *, "ok"

contains

    ! Check the count of every event: `n_ev` for x%ev, `n_elem` for
    ! foo(2)%evts(3), and zero for the others. An EVENT POST to a wrong event
    ! stops here, rather than hangs in the EVENT WAIT that follows.
    subroutine check_counts(n_ev, n_elem)
        integer, intent(in) :: n_ev, n_elem
        integer :: j, k, c, expected

        c = -1
        call event_query(x%ev, c)
        if (c /= n_ev) error stop
        do k = 1, 4
            c = -1
            call event_query(x%evts(k), c)
            if (c /= 0) error stop
        end do
        do j = 1, 2
            c = -1
            call event_query(foo(j)%ev, c)
            if (c /= 0) error stop
            do k = 1, 4
                expected = 0
                if (j == 2 .and. k == 3) expected = n_elem
                c = -1
                call event_query(foo(j)%evts(k), c)
                if (c /= expected) error stop
            end do
        end do
    end subroutine
end program
