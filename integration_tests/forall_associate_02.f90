module forall_associate_02_mod
    implicit none
contains
    subroutine aliasing_rhs_shift(t)
        real(8), intent(inout) :: t(:)
        integer :: i, n
        n = size(t)
        associate (u => t)
            forall (i=2:n) t(i) = u(i-1)
        end associate
    end subroutine

    subroutine aliasing_lhs_shift(t)
        real(8), intent(inout) :: t(:)
        integer :: i, n
        n = size(t)
        associate (u => t)
            forall (i=2:n) u(i) = t(i-1)
        end associate
    end subroutine

    subroutine aliasing_section_shift(t)
        real(8), intent(inout) :: t(:)
        integer :: i, n
        n = size(t)
        associate (u => t(1:n-1))
            forall (i=1:n-1) t(i+1) = u(i)
        end associate
    end subroutine

    subroutine aliasing_nested_shift(t)
        real(8), intent(inout) :: t(:)
        integer :: i, n
        n = size(t)
        associate (q1 => t)
            associate (q2 => q1)
                forall (i=2:n) t(i) = q2(i-1)
            end associate
        end associate
    end subroutine

    subroutine aliasing_pointer_selector(t)
        real(8), intent(inout), target :: t(:)
        real(8), pointer :: ptr(:)
        integer :: i, n
        n = size(t)
        ptr => t
        associate (u => ptr)
            forall (i=2:n) t(i) = u(i-1)
        end associate
    end subroutine

    subroutine multi_stmt_forall(t)
        real(8), intent(inout) :: t(:)
        integer :: i, n
        n = size(t)
        associate (u => t)
            forall (i=2:n)
                t(i) = u(i-1) + 10.0d0
                u(i) = t(i) * 2.0d0
            end forall
        end associate
    end subroutine
end module

program forall_associate_02
    use forall_associate_02_mod
    implicit none
    real(8) :: v(5), expected(5)

    expected = [1.0d0, 1.0d0, 2.0d0, 3.0d0, 4.0d0]

    ! 1. Aliasing RHS shifted index: t(i) = u(i-1)
    v = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0]
    call aliasing_rhs_shift(v)
    if (any(abs(v - expected) > 1d-12)) error stop 1

    ! 2. Aliasing LHS shifted index: u(i) = t(i-1)
    v = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0]
    call aliasing_lhs_shift(v)
    if (any(abs(v - expected) > 1d-12)) error stop 2

    ! 3. Aliasing section shifted index: u => t(1:n-1); t(i+1) = u(i)
    v = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0]
    call aliasing_section_shift(v)
    if (any(abs(v - expected) > 1d-12)) error stop 3

    ! 4. Nested aliasing shifted index: q1 => t; q2 => q1; t(i) = q2(i-1)
    v = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0]
    call aliasing_nested_shift(v)
    if (any(abs(v - expected) > 1d-12)) error stop 4

    ! 5. Pointer selector: ptr => t; u => ptr; t(i) = u(i-1)
    v = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0]
    call aliasing_pointer_selector(v)
    if (any(abs(v - expected) > 1d-12)) error stop 5

    ! 6. Multi-statement forall with associate
    v = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0]
    call multi_stmt_forall(v)
    if (any(abs(v - [1.0d0, 22.0d0, 24.0d0, 26.0d0, 28.0d0]) > 1d-12)) error stop 6

    print *, "PASS"
end program
