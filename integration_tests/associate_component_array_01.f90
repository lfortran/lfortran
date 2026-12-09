program associate_component_array_01
    implicit none
    type :: coeff_t
        real(8) :: k1
        real(8) :: k2
    end type

    type(coeff_t) :: coeffs(5)
    integer :: i
    do i = 1, 5
        coeffs(i)%k1 = dble(i)
        coeffs(i)%k2 = dble(i * 10)
    end do

    call update_coeffs(5, coeffs)
    if (abs(coeffs(1)%k1 - 11.0d0) > 1.0d-12) error stop 1
    if (abs(coeffs(5)%k1 - 15.0d0) > 1.0d-12) error stop 2
    if (abs(coeffs(2)%k2 - 22.0d0) > 1.0d-12) error stop 3
    if (abs(coeffs(4)%k2 - 42.0d0) > 1.0d-12) error stop 4
    if (abs(coeffs(1)%k2 - 10.0d0) > 1.0d-12) error stop 5
    print *, "ok"
contains
    subroutine update_coeffs(n, c)
        integer, intent(in) :: n
        type(coeff_t), intent(inout) :: c(n)
        associate(k1 => c(:)%k1, k2_sub => c(2:4)%k2, &
                  k1_empty => c(4:3:2)%k1, k1_rev => c(4:1:-1)%k1, &
                  k1_all_rev => c(::-1)%k1)
            if (size(k1_empty) /= 0) error stop 6
            if (size(k1_rev) /= 4) error stop 7
            if (abs(k1_rev(1) - 4.0d0) > 1.0d-12) error stop 8
            if (abs(k1_rev(4) - 1.0d0) > 1.0d-12) error stop 9
            if (size(k1_all_rev) /= 0) error stop 10
            k1 = k1 + 10.0d0
            k2_sub = k2_sub + 2.0d0
        end associate
    end subroutine
end program
