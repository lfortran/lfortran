module arrays_target_inplace_03_mod
    implicit none
    type :: plan_t
        integer :: n_3d(3)
    end type
contains
    subroutine scale_target(plan, scale, z)
        type(plan_t), intent(in) :: plan
        real(8), intent(in) :: scale
        complex(8), dimension(*), intent(inout), target :: z
        z(1:product(plan%n_3d)) = z(1:product(plan%n_3d)) * scale
    end subroutine
end module

program arrays_target_inplace_03
    use arrays_target_inplace_03_mod
    implicit none
    type(plan_t) :: p
    complex(8) :: z(8)
    integer :: i

    p%n_3d = [2, 2, 2]
    do i = 1, 8
        z(i) = cmplx(real(i, 8), real(-i, 8), kind=8)
    end do
    call scale_target(p, 0.5d0, z)
    do i = 1, 8
        if (abs(z(i) - cmplx(0.5d0 * real(i, 8), -0.5d0 * real(i, 8), kind=8)) > 1.0d-14) error stop 1
    end do
    print *, "ok"
end program
