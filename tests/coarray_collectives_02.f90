program coarray_collectives_02
    ! Optional arguments of collective subroutines given by keyword keep
    ! their positions (#20774)
    implicit none
    integer :: val, stat
    real :: r(3)
    character(len=20) :: msg

    val = this_image()
    r = 1.0
    call co_sum(val, stat=stat)
    call co_sum(r, errmsg=msg)
    call co_max(val, stat=stat, errmsg=msg)
    call co_min(val, result_image=1, errmsg=msg)
    call co_min(val, 1, stat)
    call co_broadcast(val, 1, errmsg=msg)
    call co_broadcast(val, source_image=1, stat=stat, errmsg=msg)
end program
