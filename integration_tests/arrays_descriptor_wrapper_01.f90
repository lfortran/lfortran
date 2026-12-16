module arrays_descriptor_wrapper_01_mod
    use iso_fortran_env, only: dp => real64
    implicit none
contains

    subroutine scale_and_bwd(du, u, fbc, n)
        real(dp), intent(out) :: du(:, :)
        real(dp), intent(in) :: u(:, :)
        real(dp), intent(in) :: fbc(:)
        integer, intent(in) :: n
        integer :: i, j

        do j = 1, n
            do i = 1, 16
                du(i, j) = 2.0_dp * u(i, j)
            end do
        end do
        do j = n - 1, 1, -1
            do i = 1, 16
                du(i, j) = du(i, j) - fbc(j) * du(i, j + 1)
            end do
        end do
    end subroutine scale_and_bwd

    subroutine add_one_inout(a)
        real(dp), intent(inout) :: a(:, :)
        integer :: i, j
        do j = 1, size(a, 2)
            do i = 1, size(a, 1)
                a(i, j) = a(i, j) + 1.0_dp
            end do
        end do
    end subroutine add_one_inout

end module arrays_descriptor_wrapper_01_mod

program arrays_descriptor_wrapper_01
    use iso_fortran_env, only: dp => real64
    use arrays_descriptor_wrapper_01_mod, only: scale_and_bwd, add_one_inout
    implicit none

    integer, parameter :: n = 8
    real(dp) :: u(16, n), du(16, n), fbc(n), expected(16, n)
    real(dp) :: mat(8, 4), mat_orig(8, 4)
    integer :: i, j

    do j = 1, n
        fbc(j) = 0.25_dp
        do i = 1, 16
            u(i, j) = real(i + 10 * j, dp)
        end do
    end do

    call scale_and_bwd(du, u, fbc, n)

    expected = 2.0_dp * u
    do j = n - 1, 1, -1
        expected(:, j) = expected(:, j) - fbc(j) * expected(:, j + 1)
    end do
    if (maxval(abs(du - expected)) > 1.0e-12_dp) error stop 1

    ! Test non-contiguous strided slice through intent(inout)
    do j = 1, 4
        do i = 1, 8
            mat(i, j) = real(i * 10 + j, dp)
        end do
    end do
    mat_orig = mat
    call add_one_inout(mat(1:8:2, 1:4:2))
    do j = 1, 4
        do i = 1, 8
            if (mod(i, 2) == 1 .and. mod(j, 2) == 1) then
                if (abs(mat(i, j) - (mat_orig(i, j) + 1.0_dp)) > 1.0e-12_dp) error stop 2
            else
                if (abs(mat(i, j) - mat_orig(i, j)) > 1.0e-12_dp) error stop 3
            end if
        end do
    end do

    print *, "ok"
end program arrays_descriptor_wrapper_01
