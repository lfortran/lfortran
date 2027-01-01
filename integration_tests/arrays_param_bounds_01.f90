module arrays_param_bounds_01_mod
    implicit none
    integer, parameter :: ims = 1, ime = 5, kms = 1, kme = 4, jms = 3, jme = 5
    integer, parameter :: LO(3) = [ims - 1, kms - 2, jms - 1]
    integer, parameter :: HI(3) = [ime + 1, kme + 1, jme + 1]
contains
    subroutine check_bounds(p)
        real, intent(in) :: p(LO(1):HI(1), LO(2):HI(2), LO(3):HI(3))
        if (any(lbound(p) /= LO)) error stop 1
        if (any(ubound(p) /= HI)) error stop 2
        if (any(shape(p) /= HI - LO + 1)) error stop 3
        if (abs(p(0, -1, 2) - 10.0) > 1.0e-6) error stop 4
        if (abs(p(6, 5, 6) - 20.0) > 1.0e-6) error stop 5
        if (abs(p(2, 1, 4) - 1.0) > 1.0e-6) error stop 6
    end subroutine

    subroutine caller()
        real, allocatable :: a(:, :, :)
        allocate(a(LO(1):HI(1), LO(2):HI(2), LO(3):HI(3)))
        a = 1.0
        a(0, -1, 2) = 10.0
        a(6, 5, 6) = 20.0
        call check_bounds(a)
    end subroutine
end module

program arrays_param_bounds_01
    use arrays_param_bounds_01_mod
    implicit none
    real, allocatable :: b(:, :, :)

    call caller()

    allocate(b(LO(1):HI(1), LO(2):HI(2), LO(3):HI(3)))
    b = 1.0
    b(0, -1, 2) = 10.0
    b(6, 5, 6) = 20.0
    call check_bounds(b)
    print *, "ok"
end program
