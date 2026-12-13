program real10_module_02
    use, intrinsic :: ieee_arithmetic, only: ieee_is_negative
    use real10_module_02_mod, only: arr1d, arr2d, arr_empty, sentinel
    implicit none
    real(10) :: a1(6), a2(2, 3), doubled(6), s
    integer :: i

    if (sentinel /= 73) error stop "sentinel"
    if (size(arr_empty) /= 0) error stop "arr_empty"

    a1 = arr1d
    a2 = arr2d

    ! 1D element checks including signed zeros
    if (a1(1) /= 0.0_10 .or. ieee_is_negative(a1(1))) error stop "arr1d(1)"
    if (a1(2) /= 0.0_10 .or. .not. ieee_is_negative(a1(2))) error stop "arr1d(2)"
    if (a1(3) /= 1.0_10) error stop "arr1d(3)"
    if (a1(4) /= -2.5_10) error stop "arr1d(4)"
    if (a1(5) /= 42.125_10) error stop "arr1d(5)"
    if (abs(a1(6) - 3.141592653589793238_10) > 4.0_10 * epsilon(1.0_10)) error stop "arr1d(6)"

    ! Runtime-indexed access and array expression
    doubled = 2.0_10 * arr1d
    s = 0.0_10
    do i = 1, 5
        if (doubled(i) /= 2.0_10 * a1(i)) error stop "doubled"
        s = s + arr1d(i)
    end do
    if (s /= 40.625_10) error stop "sum_1d"

    ! 2D element checks and sum
    if (a2(1, 1) /= -1.5_10) error stop "arr2d(1,1)"
    if (a2(2, 1) /= 0.25_10) error stop "arr2d(2,1)"
    if (a2(1, 2) /= 3.5_10) error stop "arr2d(1,2)"
    if (a2(2, 2) /= 0.0_10 .or. .not. ieee_is_negative(a2(2, 2))) error stop "arr2d(2,2)"
    if (a2(1, 3) /= 8.75_10) error stop "arr2d(1,3)"
    if (a2(2, 3) /= 16.5_10) error stop "arr2d(2,3)"
    if (sum(arr2d) /= 27.5_10) error stop "sum_2d"
end program real10_module_02
