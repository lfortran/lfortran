program system_status_01
    implicit none
    integer :: st
    st = 0
    call system('exit 2', st)
    if (st == 0) error stop 1
    st = -1
    call system('exit 0', st)
    if (st /= 0) error stop 2
end program system_status_01
