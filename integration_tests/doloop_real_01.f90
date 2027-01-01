program doloop_real_01
    implicit none
    double precision :: x, total, last_x
    real :: y
    integer :: count

    ! Double precision positive step
    total = 0.0d0
    count = 0
    do x = 3.0d0, 3.55d0, 0.1d0
        total = total + x
        count = count + 1
    end do
    if (count /= 6) error stop 1
    if (abs(total - 19.5d0) > 1.0d-12) error stop 2
    if (abs(x - 3.6d0) > 1.0d-12) error stop 3

    ! Default step = 1.0 and EXIT
    last_x = 0.0d0
    do x = 1.5d0, 5.5d0
        last_x = x
        if (x > 3.0d0) exit
    end do
    if (abs(last_x - 3.5d0) > 1.0d-12) error stop 4
    if (abs(x - 3.5d0) > 1.0d-12) error stop 5

    ! Negative step with CYCLE
    count = 0
    do y = 2.0, 0.0, -0.5
        if (abs(y - 1.0) < 1.0e-5) cycle
        count = count + 1
    end do
    if (count /= 4) error stop 6

    ! Zero-trip loop preserves start value
    count = 0
    do x = 5.0d0, 1.0d0, 0.5d0
        count = count + 1
    end do
    if (count /= 0) error stop 7
    if (abs(x - 5.0d0) > 1.0d-12) error stop 8

    print *, "ok"
end program
