program cmplx_scalar_array_01
    implicit none
    integer, parameter :: dp = 8
    real(4) :: a(3), mat(2, 2)
    real(4), allocatable :: alloc_a(:)
    real(8) :: b(3)
    integer :: iarr(3)
    complex(dp) :: z(3), zmat(2, 2)
    complex(4) :: z4(3)

    a = [1.0_4, 2.0_4, 3.0_4]
    b = [1.0_dp, 2.0_dp, 3.0_dp]
    iarr = [4, 5, 6]
    allocate(alloc_a(3))
    alloc_a = [1.5_4, 2.5_4, 3.5_4]
    mat = reshape([1.0_4, 2.0_4, 3.0_4, 4.0_4], [2, 2])

    ! Mixed real(8) scalar and real(4) array with kind=8
    z = cmplx(0.0_dp, -a, kind=dp)
    if (any(abs(real(z, dp)) > 1.0e-12_dp)) error stop 1
    if (any(abs(aimag(z) - (-real(a, dp))) > 1.0e-6_dp)) error stop 2

    z = cmplx(a, 0.0_dp, kind=dp)
    if (any(abs(real(z, dp) - real(a, dp)) > 1.0e-6_dp)) error stop 3
    if (any(abs(aimag(z)) > 1.0e-12_dp)) error stop 4

    ! Same kind real(8) scalar and real(8) array with kind=8
    z = cmplx(0.0_dp, -b, kind=dp)
    if (any(abs(real(z, dp)) > 1.0e-12_dp)) error stop 5
    if (any(abs(aimag(z) - (-b)) > 1.0e-12_dp)) error stop 6

    z = cmplx(b, 0.0_dp, kind=dp)
    if (any(abs(real(z, dp) - b) > 1.0e-12_dp)) error stop 7
    if (any(abs(aimag(z)) > 1.0e-12_dp)) error stop 8

    ! Default kind=4 with scalar first, array second
    z4 = cmplx(1.0_4, a)
    if (any(abs(real(z4) - 1.0_4) > 1.0e-6_4)) error stop 9
    if (any(abs(aimag(z4) - a) > 1.0e-6_4)) error stop 10

    ! Allocatable real(4) array
    z = cmplx(0.0_dp, -alloc_a, kind=dp)
    if (any(abs(real(z, dp)) > 1.0e-12_dp)) error stop 11
    if (any(abs(aimag(z) - (-real(alloc_a, dp))) > 1.0e-6_dp)) error stop 12

    ! Mixed integer and real scalar/array
    z = cmplx(2, -a, kind=dp)
    if (any(abs(real(z, dp) - 2.0_dp) > 1.0e-12_dp)) error stop 13
    if (any(abs(aimag(z) - (-real(a, dp))) > 1.0e-6_dp)) error stop 14

    z = cmplx(0.0_dp, iarr, kind=dp)
    if (any(abs(real(z, dp)) > 1.0e-12_dp)) error stop 15
    if (any(abs(aimag(z) - real(iarr, dp)) > 1.0e-12_dp)) error stop 16

    ! 2D array
    zmat = cmplx(0.0_dp, -mat, kind=dp)
    if (any(abs(real(zmat, dp)) > 1.0e-12_dp)) error stop 17
    if (any(abs(aimag(zmat) - (-real(mat, dp))) > 1.0e-6_dp)) error stop 18

    ! Pass directly as actual arguments
    call check_arr_dp(cmplx(0.0_dp, -a, kind=dp), [0.0_dp, 0.0_dp, 0.0_dp], [-1.0_dp, -2.0_dp, -3.0_dp])
    call check_arr_dp(cmplx(0.0_dp, -alloc_a, kind=dp), [0.0_dp, 0.0_dp, 0.0_dp], [-1.5_dp, -2.5_dp, -3.5_dp])
    call check_arr_sp(cmplx(1.0_4, a), [1.0_4, 1.0_4, 1.0_4], [1.0_4, 2.0_4, 3.0_4])

    ! Direct print of cmplx(scalar, array)
    print *, cmplx(0.0_dp, -alloc_a, kind=dp)
    print *, cmplx(1.0_4, a)

    deallocate(alloc_a)
contains
    subroutine check_arr_dp(arr, exp_re, exp_im)
        complex(dp), intent(in) :: arr(:)
        real(dp), intent(in) :: exp_re(:), exp_im(:)
        if (size(arr) /= size(exp_re)) error stop 19
        if (any(abs(real(arr, dp) - exp_re) > 1.0e-6_dp)) error stop 20
        if (any(abs(aimag(arr) - exp_im) > 1.0e-6_dp)) error stop 21
    end subroutine

    subroutine check_arr_sp(arr, exp_re, exp_im)
        complex(4), intent(in) :: arr(:)
        real(4), intent(in) :: exp_re(:), exp_im(:)
        if (size(arr) /= size(exp_re)) error stop 22
        if (any(abs(real(arr) - exp_re) > 1.0e-6_4)) error stop 23
        if (any(abs(aimag(arr) - exp_im) > 1.0e-6_4)) error stop 24
    end subroutine
end program cmplx_scalar_array_01
