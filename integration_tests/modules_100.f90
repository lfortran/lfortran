program modules_100
    ! A module compiled on its own holds no intrinsics of the bind(c)
    ! procedures of the modules it uses (#19707).
    use modules_100_m1, only: count_nonblank
    use modules_100_m2, only: twice, shifted
    implicit none
    if (count_nonblank(4) /= 6) error stop
    if (twice(1) /= 6) error stop
    if (shifted(5) /= 80) error stop
    print *, "ok"
end program
