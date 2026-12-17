program intrinsics_531
    ! A successful collective subroutine assigns zero to STAT and leaves
    ! ERRMSG unchanged (#20774). A single image always succeeds.
    implicit none
    integer :: i, stat
    real :: r(3)
    character(len=8) :: msg

    i = 5
    stat = 42
    call co_broadcast(i, 1, stat)
    if (stat /= 0) error stop 1
    if (i /= 5) error stop 2

    stat = 42
    msg = "unset"
    call co_broadcast(i, source_image=1, stat=stat, errmsg=msg)
    if (stat /= 0) error stop 3
    if (msg /= "unset") error stop 4
    if (i /= 5) error stop 5

    stat = 42
    call co_sum(i, stat=stat)
    if (stat /= 0) error stop 6
    if (i /= 5) error stop 7

    stat = 42
    call co_sum(i, 1, stat, msg)
    if (stat /= 0) error stop 8
    if (msg /= "unset") error stop 9
    if (i /= 5) error stop 10

    stat = 42
    call co_min(i, stat=stat, errmsg=msg)
    if (stat /= 0) error stop 11
    if (msg /= "unset") error stop 12
    if (i /= 5) error stop 13

    stat = 42
    call co_max(i, result_image=1, stat=stat)
    if (stat /= 0) error stop 14
    if (i /= 5) error stop 15

    r = [1.0, 2.0, 3.0]
    stat = 42
    call co_sum(r, stat=stat)
    if (stat /= 0) error stop 16
    if (any(r /= [1.0, 2.0, 3.0])) error stop 17

    stat = 42
    call co_max(r, errmsg=msg)
    if (stat /= 42) error stop 18
    if (msg /= "unset") error stop 19

    print *, "ok"
end program intrinsics_531
