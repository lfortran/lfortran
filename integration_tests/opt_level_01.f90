program opt_level_01
    implicit none
    integer :: i, s
    real(8) :: arr(10), total

    s = 0
    do i = 1, 10
        s = s + i * i
        arr(i) = real(i, 8) * 1.5d0
    end do
    if (s /= 385) error stop

    total = sum(arr)
    if (abs(total - 82.5d0) > 1.0d-12) error stop
    print *, s, total
end program
