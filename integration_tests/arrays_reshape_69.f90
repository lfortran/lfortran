program arrays_reshape_69
    ! reshape with order= of an array constructor that is not folded at
    ! compile time, in the initialization of a variable (#14262)
    implicit none
    complex(10), parameter :: mz = (1.0_10, 2.0_10)
    complex(10) :: m(2, 2) = reshape([mz, 2*mz, 3*mz, 4*mz], [2, 2], order=[2, 1])
    real(10) :: r(2, 2) = reshape([1.0_10, 2.0_10, 3.0_10, 4.0_10], [2, 2], order=[2, 1])
    if (any(abs(real(m) - reshape([1.0_10, 3.0_10, 2.0_10, 4.0_10], [2, 2])) > 1e-12_10)) error stop 1
    if (any(abs(aimag(m) - reshape([2.0_10, 6.0_10, 4.0_10, 8.0_10], [2, 2])) > 1e-12_10)) error stop 2
    if (any(abs(r - reshape([1.0_10, 3.0_10, 2.0_10, 4.0_10], [2, 2])) > 1e-12_10)) error stop 3
    print *, "ok"
end program arrays_reshape_69
