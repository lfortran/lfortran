program test_ieee_class_01
    ! ieee_class and ieee_is_normal for the real kinds with 18 and 33
    ! decimal digits (real(10) and real(16) on x86).
    use, intrinsic :: ieee_arithmetic
    implicit none
    integer, parameter :: xp = selected_real_kind(18)
    integer, parameter :: qp = selected_real_kind(33)

    call check_xp()
    call check_qp()

contains

    subroutine check_xp()
        real(xp) :: x, v(10)
        type(ieee_class_type) :: c(10)
        logical :: normal(10)
        integer :: i
        x = 1.0_xp
        c = [ieee_quiet_nan, ieee_negative_inf, ieee_negative_normal, &
            ieee_negative_denormal, ieee_negative_zero, ieee_positive_zero, &
            ieee_positive_denormal, ieee_positive_normal, ieee_positive_inf, &
            ieee_positive_normal]
        normal = [.false., .false., .true., .false., .true., .true., &
            .false., .true., .false., .true.]
        do i = 1, 9
            v(i) = ieee_value(x, c(i))
        end do
        v(10) = huge(x)
        do i = 1, 10
            if (.not. (ieee_class(v(i)) == c(i))) error stop
            if (ieee_is_normal(v(i)) .neqv. normal(i)) error stop
        end do
        if (any(ieee_is_normal(v) .neqv. normal)) error stop
        if (.not. (ieee_class(-2.5_xp) == ieee_negative_normal)) error stop
        v(1) = ieee_value(x, ieee_signaling_nan)
        if (.not. (ieee_class(v(1)) == ieee_signaling_nan)) error stop
        if (ieee_is_normal(v(1))) error stop
        if (.not. (ieee_class(tiny(x)) == ieee_positive_normal)) error stop
        if (.not. ieee_is_normal(tiny(x))) error stop
        if (ieee_class(-x) /= ieee_negative_normal) error stop
    end subroutine

    subroutine check_qp()
        real(qp) :: x, v(10)
        type(ieee_class_type) :: c(10)
        logical :: normal(10)
        integer :: i
        x = 1.0_qp
        c = [ieee_quiet_nan, ieee_negative_inf, ieee_negative_normal, &
            ieee_negative_denormal, ieee_negative_zero, ieee_positive_zero, &
            ieee_positive_denormal, ieee_positive_normal, ieee_positive_inf, &
            ieee_positive_normal]
        normal = [.false., .false., .true., .false., .true., .true., &
            .false., .true., .false., .true.]
        do i = 1, 9
            v(i) = ieee_value(x, c(i))
        end do
        v(10) = huge(x)
        do i = 1, 10
            if (.not. (ieee_class(v(i)) == c(i))) error stop
            if (ieee_is_normal(v(i)) .neqv. normal(i)) error stop
        end do
        if (any(ieee_is_normal(v) .neqv. normal)) error stop
        if (.not. (ieee_class(-2.5_qp) == ieee_negative_normal)) error stop
        v(1) = ieee_value(x, ieee_signaling_nan)
        if (.not. (ieee_class(v(1)) == ieee_signaling_nan)) error stop
        if (ieee_is_normal(v(1))) error stop
        if (.not. (ieee_class(tiny(x)) == ieee_positive_normal)) error stop
        if (.not. (ieee_class(tiny(x) / 2) == ieee_positive_denormal)) error stop
        if (.not. ieee_is_normal(tiny(x))) error stop
        if (ieee_is_normal(tiny(x) / 2)) error stop
        if (ieee_class(-x) /= ieee_negative_normal) error stop
    end subroutine

end program test_ieee_class_01
