program coarray_error_stop_01
    implicit none
    integer :: k, n, stat
    character(len=5) :: msg
    character(len=32) :: arg
    k = 1
    msg = "boom"
    ! optionally accept an integer on the command line to run a particular subtest
    call get_command_argument(1, arg, status=stat)
    if (stat == 0) then
        read(arg, *, iostat=stat) n
        if (stat == 0) k = n
    end if
    if (k == 5) error stop
    if (k == 6) error stop 7
    if (k == 7) error stop "text"
    if (k == 8) error stop k
    if (k == 9) error stop msg
    if (k == 11) error stop 7_8
    if (k == 12) error stop int(k, 2)
    call s(k)
contains
    subroutine s(n)
        integer, intent(in) :: n
        if (n == 10) error stop "in a subroutine"
    end subroutine
end program
