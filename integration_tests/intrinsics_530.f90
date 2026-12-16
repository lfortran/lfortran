program intrinsics_530
    ! maskr(bit_size - 1) with a run-time argument, for every integer kind
    implicit none
    integer :: r
    r = 7
    if (maskr(r, 1) /= huge(0_1)) error stop 1
    r = 15
    if (maskr(r, 2) /= huge(0_2)) error stop 2
    r = 31
    if (maskr(r, 4) /= huge(0_4)) error stop 3
    r = 63
    if (maskr(r, 8) /= huge(0_8)) error stop 4
    r = 0
    if (maskr(r, 4) /= 0) error stop 5
    r = 1
    if (maskr(r, 8) /= 1_8) error stop 6
    r = 32
    if (maskr(r, 4) /= -1) error stop 7
    r = 64
    if (maskr(r, 8) /= -1_8) error stop 8
    print *, "ok"
end program
