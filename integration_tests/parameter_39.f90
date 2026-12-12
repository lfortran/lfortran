module parameter_39_mod1
    implicit none
    integer, parameter :: sz(3) = [2, 5, 3]
    integer, parameter :: sz0(0:2) = [4, 6, 8]
    integer, parameter :: k_mm(3) = [1, 2, 3]
contains
    subroutine check_local_array(k, expected)
        integer, intent(in) :: k, expected
        integer :: c(sz(k))
        integer :: i
        if (size(c) /= expected) error stop 1
        do i = 1, size(c)
            c(i) = i * 10
        end do
        if (sum(c) /= expected * (expected + 1) * 5) error stop 2
    end subroutine check_local_array

    subroutine check_local_zero_lb(k, expected)
        integer :: k
        integer, intent(in) :: expected
        integer :: c(sz0(k))
        if (size(c) /= expected) error stop 3
        c = 1
        if (sum(c) /= expected) error stop 4
    end subroutine check_local_zero_lb

    subroutine get_coeff(i, aw)
        integer, intent(in) :: i
        real(8), dimension(k_mm(i)*2), intent(out) :: aw
        if (size(aw) /= k_mm(i)*2) error stop 5
        aw(:) = 1.0d0
    end subroutine get_coeff

    subroutine check_char_len(k, expected)
        integer, intent(in) :: k, expected
        character(len=sz(k)) :: str
        if (len(str) /= expected) error stop 6
        str = "ab"
        if (str(1:2) /= "ab") error stop 7
    end subroutine check_char_len
end module parameter_39_mod1

module parameter_39_mod2
    use parameter_39_mod1, only: sz, k_mm
    implicit none
contains
    subroutine cross_mod_sub(k, aw)
        integer, intent(in) :: k
        real(8), dimension(k_mm(k)*2), intent(out) :: aw
        integer :: local_buf(sz(k))
        if (size(local_buf) /= sz(k)) error stop 8
        local_buf = 2
        if (sum(local_buf) /= 2 * sz(k)) error stop 9
        aw(:) = 3.0d0
    end subroutine cross_mod_sub
end module parameter_39_mod2

program parameter_39
    use parameter_39_mod1, only: check_local_array, check_local_zero_lb, &
        get_coeff, check_char_len
    use parameter_39_mod2, only: cross_mod_sub
    implicit none
    real(8) :: aw4(4), aw6(6)

    call check_local_array(1, 2)
    call check_local_array(2, 5)
    call check_local_array(3, 3)

    call check_local_zero_lb(0, 4)
    call check_local_zero_lb(2, 8)

    call get_coeff(2, aw4)
    if (abs(sum(aw4) - 4.0d0) > 1.0d-12) error stop 10

    call check_char_len(2, 5)

    call cross_mod_sub(3, aw6)
    if (abs(sum(aw6) - 18.0d0) > 1.0d-12) error stop 11

    print *, "ok"
end program parameter_39
