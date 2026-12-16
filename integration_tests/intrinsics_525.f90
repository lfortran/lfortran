program intrinsics_525
    ! Test keyword argument a= for dble, float, and dfloat (#17356)
    implicit none
    integer, parameter :: dp = kind(1.0d0)
    integer :: i, ia(2)
    real :: r, ra(2)
    complex :: c
    real(dp) :: d_arr(2)
    real :: f_arr(2)

    i = 3
    ia = [1, 2]
    r = 2.5
    ra = [1.5, 2.5]
    c = (4.0, -7.0)

    if (abs(dble(a=i) - 3.0_dp) > 1e-12_dp) error stop 1
    if (abs(float(a=i) - 3.0) > 1e-6) error stop 2
    if (abs(dfloat(a=i) - 3.0_dp) > 1e-12_dp) error stop 3

    d_arr = dble(a=ia)
    if (any(abs(d_arr - [1.0_dp, 2.0_dp]) > 1e-12_dp)) error stop 4

    f_arr = float(a=ia)
    if (any(abs(f_arr - [1.0, 2.0]) > 1e-6)) error stop 5

    d_arr = dfloat(a=ia)
    if (any(abs(d_arr - [1.0_dp, 2.0_dp]) > 1e-12_dp)) error stop 6

    if (abs(dble(a=r) - 2.5_dp) > 1e-12_dp) error stop 7
    d_arr = dble(a=ra)
    if (any(abs(d_arr - [1.5_dp, 2.5_dp]) > 1e-12_dp)) error stop 8

    if (abs(dble(a=c) - 4.0_dp) > 1e-12_dp) error stop 9

    ! Compile-time constant folding with keyword a=
    if (abs(dble(a=5) - 5.0_dp) > 1e-12_dp) error stop 10
    if (abs(float(a=5) - 5.0) > 1e-6) error stop 11
    if (abs(dfloat(a=5) - 5.0_dp) > 1e-12_dp) error stop 12

    print *, "ok"
end program intrinsics_525
