program intrinsics_erf_libm_01
    implicit none
    real(4) :: x4, r4
    real(8) :: x8, r8
    integer :: i

    do i = -5, 5
        x4 = real(i, 4) * 0.35e0
        r4 = erf(x4) + erfc(x4)
        if (abs(r4 - 1.0e0) > 1.0e-5) error stop 1

        x8 = real(i, 8) * 0.35d0
        r8 = erf(x8) + erfc(x8)
        if (abs(r8 - 1.0d0) > 1.0d-13) error stop 2
    end do

    if (abs(erf(0.0d0)) > 1.0d-15) error stop 3
    if (abs(erfc(0.0d0) - 1.0d0) > 1.0d-15) error stop 4
    print *, "ok"
end program
