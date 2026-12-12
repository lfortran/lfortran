module nested_vars_39_mod
    use iso_fortran_env, only: dp => real64
    implicit none
contains

    subroutine check_in_subroutine()
        complex(dp), parameter :: mat(2, 2) = reshape([1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp], [2, 2])
        call inner_sub()
        if (abs(inner_fn(2, 2) - (4.0_dp, 0.0_dp)) > 1.0e-12_dp) error stop 12
    contains
        subroutine inner_sub()
            complex(dp) :: scaled(2, 2)
            scaled = 2.0_dp * mat
            if (abs(scaled(1, 1) - (2.0_dp, 0.0_dp)) > 1.0e-12_dp .or. &
                abs(scaled(2, 1) - (4.0_dp, 0.0_dp)) > 1.0e-12_dp .or. &
                abs(scaled(1, 2) - (6.0_dp, 0.0_dp)) > 1.0e-12_dp .or. &
                abs(scaled(2, 2) - (8.0_dp, 0.0_dp)) > 1.0e-12_dp) error stop 13
        end subroutine inner_sub

        complex(dp) function inner_fn(i, j) result(v)
            integer, intent(in) :: i, j
            v = mat(i, j)
        end function inner_fn
    end subroutine check_in_subroutine

end module nested_vars_39_mod

program nested_vars_39
    use iso_fortran_env, only: dp => real64
    use nested_vars_39_mod, only: check_in_subroutine
    implicit none

    integer, parameter :: i1(4) = [1, 2, 3, 4]
    integer, parameter :: i2(2, 2) = reshape([1, 2, 3, 4], [2, 2])
    real(dp), parameter :: r1(4) = [1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp]
    real(dp), parameter :: r2(2, 2) = reshape([1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp], [2, 2])
    real(dp), parameter :: r2_cast(2, 2) = reshape([1, 2, 3, 4], [2, 2])
    complex(dp), parameter :: c1(2) = [(1.0_dp, 2.0_dp), (3.0_dp, 4.0_dp)]
    complex(dp), parameter :: c2_nocast(2, 2) = reshape( &
        [(1.0_dp, 0.0_dp), (0.0_dp, 1.0_dp), (0.0_dp, -1.0_dp), (1.0_dp, 0.0_dp)], [2, 2])
    complex(dp), parameter :: identity(2, 2) = reshape([1.0_dp, 0.0_dp, 0.0_dp, 1.0_dp], [2, 2])

    call check_in_program()
    if (abs(real(get_identity_diag(1)) - 1.0_dp) > 1.0e-12_dp) error stop 10
    if (abs(real(get_identity_diag(2)) - 1.0_dp) > 1.0e-12_dp) error stop 11
    call check_in_subroutine()

contains

    subroutine check_in_program()
        real(dp) :: r_scaled(2, 2)
        complex(dp) :: gauge(2, 2)

        if (any(i1 /= [1, 2, 3, 4])) error stop 1
        if (i2(1, 1) /= 1 .or. i2(2, 1) /= 2 .or. i2(1, 2) /= 3 .or. i2(2, 2) /= 4) error stop 2

        if (any(abs(r1 - [1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp]) > 1.0e-12_dp)) error stop 3
        if (abs(r2(1, 1) - 1.0_dp) > 1.0e-12_dp .or. abs(r2(2, 1) - 2.0_dp) > 1.0e-12_dp .or. &
            abs(r2(1, 2) - 3.0_dp) > 1.0e-12_dp .or. abs(r2(2, 2) - 4.0_dp) > 1.0e-12_dp) error stop 4
        r_scaled = 2.0_dp * r2_cast
        if (abs(r_scaled(1, 1) - 2.0_dp) > 1.0e-12_dp .or. abs(r_scaled(2, 1) - 4.0_dp) > 1.0e-12_dp .or. &
            abs(r_scaled(1, 2) - 6.0_dp) > 1.0e-12_dp .or. abs(r_scaled(2, 2) - 8.0_dp) > 1.0e-12_dp) error stop 5

        if (abs(c1(1) - (1.0_dp, 2.0_dp)) > 1.0e-12_dp .or. &
            abs(c1(2) - (3.0_dp, 4.0_dp)) > 1.0e-12_dp) error stop 6
        if (abs(c2_nocast(1, 1) - (1.0_dp, 0.0_dp)) > 1.0e-12_dp .or. &
            abs(c2_nocast(2, 1) - (0.0_dp, 1.0_dp)) > 1.0e-12_dp .or. &
            abs(c2_nocast(1, 2) - (0.0_dp, -1.0_dp)) > 1.0e-12_dp .or. &
            abs(c2_nocast(2, 2) - (1.0_dp, 0.0_dp)) > 1.0e-12_dp) error stop 7

        gauge = 0.5_dp * identity
        if (abs(gauge(1, 1) - (0.5_dp, 0.0_dp)) > 1.0e-12_dp .or. &
            abs(gauge(2, 1) - (0.0_dp, 0.0_dp)) > 1.0e-12_dp .or. &
            abs(gauge(1, 2) - (0.0_dp, 0.0_dp)) > 1.0e-12_dp .or. &
            abs(gauge(2, 2) - (0.5_dp, 0.0_dp)) > 1.0e-12_dp) error stop 8
    end subroutine check_in_program

    complex(dp) function get_identity_diag(k) result(res)
        integer, intent(in) :: k
        res = identity(k, k)
    end function get_identity_diag

end program nested_vars_39
