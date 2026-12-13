program coarray_error_stop_01
    implicit none
    integer :: k
    character(len=5) :: msg
    k = 1
    msg = "boom"
    if (k == 5) error stop
    if (k == 6) error stop 7
    if (k == 7) error stop "text"
    if (k == 8) error stop k
    if (k == 9) error stop msg
    call s(k)
contains
    subroutine s(n)
        integer, intent(in) :: n
        if (n == 10) error stop "in a subroutine"
    end subroutine
end program
