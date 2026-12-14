module real10_module_02_mod
    implicit none
    real(10), parameter :: arr1d(6) = [ &
        0.0_10, -0.0_10, 1.0_10, -2.5_10, 42.125_10, 3.141592653589793238_10]
    real(10), parameter :: arr2d(2, 3) = reshape( &
        [-1.5_10, 0.25_10, 3.5_10, -0.0_10, 8.75_10, 16.5_10], [2, 3])
    real(10), parameter :: arr_empty(0) = [real(10) ::]
    integer, parameter :: sentinel = 73
end module real10_module_02_mod
