! WAIT statement. Data transfers are complete when the READ or WRITE statement
! ends, so WAIT has nothing left to do except to define the IOSTAT= variable.
module wait_statement_01_mod
    implicit none
    integer :: calls = 0
contains
    integer function next_unit(u)
        integer, intent(in) :: u
        calls = calls + 1
        next_unit = u
    end function
end module

program wait_statement_01
    use wait_statement_01_mod
    implicit none
    integer, asynchronous :: list(3) = [7, 8, 9], back(3)
    integer :: u, tag, wait, i
    integer(8) :: ios8
    integer :: ios
    character(20) :: msg

    open(newunit=u, status="scratch", form="unformatted", asynchronous="yes")
    write(u, asynchronous="yes", id=tag) list
    wait(u)
    wait (unit=u)
    wait(u, id=tag, iostat=ios, iomsg=msg)
    if (ios /= 0) error stop
    ios8 = -3
    msg = "unchanged"
    wait(unit=u, iostat=ios8, iomsg=msg, err=10, end=10, eor=10)
    if (ios8 /= 0) error stop
    if (msg /= "unchanged") error stop
    write(u) 10
    rewind(u)
    read(u, asynchronous="yes") back
    wait(u)
    if (any(back /= list)) error stop
    ! the position in the file does not change
    read(u) i
    if (i /= 10) error stop

    ! a unit that is not connected is allowed
    ios = 5
    wait(4711, iostat=ios)
    if (ios /= 0) error stop
    wait(4711)

    ! the expressions are evaluated once
    wait(next_unit(u))
    if (calls /= 1) error stop

    if (calls == 1) wait(u)
    goto 20
10  error stop
20  wait(u, err=10)
    close(u)

    ! WAIT is still a name
    wait = 4
    do i = 1, 2
        wait = wait + i
    end do
    if (wait /= 7) error stop
    print *, "ok"
end program
