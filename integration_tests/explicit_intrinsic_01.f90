program explicit_intrinsic_01
    implicit none
    integer :: abs(3)
    abs = [10, 20, 30]
    block
        intrinsic :: abs
        if (abs(-4) /= 4) error stop
        block
            if (abs(-7) /= 7) error stop
        end block
    end block
    if (abs(2) /= 20) error stop
end program explicit_intrinsic_01
