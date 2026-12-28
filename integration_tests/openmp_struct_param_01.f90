module openmp_struct_param_01_mod
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, &
        ieee_positive_inf, ieee_is_nan, ieee_is_finite
    implicit none

    type :: pair_t
        integer :: a
        integer :: b
    end type

    type(pair_t), parameter :: mod_pair = pair_t(10, 20)

contains

    integer function sum_pair(p) result(res)
        type(pair_t), intent(in) :: p
        res = p%a + p%b
    end function

    subroutine fill_with_same_module_params(x, s)
        double precision, intent(out) :: x(:)
        integer, intent(out) :: s(:)
        integer :: i

        !$omp parallel do
        do i = 1, size(x)
            if (mod(i, 2) == 0) then
                x(i) = ieee_value(1.0d0, ieee_quiet_nan)
            else
                x(i) = ieee_value(1.0d0, ieee_positive_inf)
            end if
            s(i) = sum_pair(mod_pair) + i
        end do
        !$omp end parallel do
    end subroutine

end module

program openmp_struct_param_01
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, &
        ieee_is_nan, ieee_is_finite
    use openmp_struct_param_01_mod, only: pair_t, mod_pair, sum_pair, &
        fill_with_same_module_params
    implicit none

    type :: local_t
        integer :: v
    end type

    type(pair_t), parameter :: local_mod_pair = pair_t(3, 4)
    type(local_t), parameter :: local_only = local_t(7)

    double precision :: x(4), y(4)
    integer :: s(4), t(4)
    integer :: i

    call fill_with_same_module_params(x, s)
    do i = 1, 4
        if (mod(i, 2) == 0) then
            if (.not. ieee_is_nan(x(i))) error stop 1
        else
            if (ieee_is_finite(x(i)) .or. ieee_is_nan(x(i))) error stop 2
        end if
        if (s(i) /= 30 + i) error stop 3
    end do

    !$omp parallel do
    do i = 1, 4
        y(i) = ieee_value(1.0d0, ieee_quiet_nan)
        t(i) = sum_pair(mod_pair) + sum_pair(local_mod_pair) + local_only%v + i
    end do
    !$omp end parallel do

    do i = 1, 4
        if (.not. ieee_is_nan(y(i))) error stop 4
        if (t(i) /= 30 + 7 + 7 + i) error stop 5
    end do

    print *, "ok"
end program
