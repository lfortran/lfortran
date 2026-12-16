module separate_compilation_84a_matmul
    implicit none

    abstract interface
        subroutine matmul_iface(rhs, u, f, ibc, rhs_b, rhs_t, bcs_b, bcs_t)
            real, intent(in) :: rhs(:, :), u(:, :)
            real, intent(out) :: f(:, :)
            integer, intent(in) :: ibc
            real, intent(in), optional :: rhs_b(:, 0:), rhs_t(0:, :)
            real, intent(out), optional :: bcs_b(:), bcs_t(:)
        end subroutine matmul_iface
    end interface

contains

    subroutine matmul_3d(rhs, u, f, ibc, rhs_b, rhs_t, bcs_b, bcs_t)
        real, intent(in) :: rhs(:, :), u(:, :)
        real, intent(out) :: f(:, :)
        integer, intent(in) :: ibc
        real, intent(in), optional :: rhs_b(:, 0:), rhs_t(0:, :)
        real, intent(out), optional :: bcs_b(:), bcs_t(:)
        f = rhs(1, 2)*u + ibc
        if (present(bcs_b)) then
            bcs_b = 1.0
        end if
        if (present(bcs_t)) then
            bcs_t = 2.0
        end if
        if (present(rhs_b) .and. present(rhs_t)) then
            f = f + rhs_b(1, 0) + rhs_t(0, 1)
        end if
    end subroutine matmul_3d

end module separate_compilation_84a_matmul

module separate_compilation_84a
    use separate_compilation_84a_matmul
    implicit none

    type :: deriv_dt
        procedure(matmul_iface), pointer, nopass :: matmul => null()
    end type deriv_dt

contains

    subroutine deriv_init(g)
        type(deriv_dt), intent(inout) :: g
        g%matmul => matmul_3d
    end subroutine deriv_init

end module separate_compilation_84a
