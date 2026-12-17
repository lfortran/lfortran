module optional_23_mod
    implicit none
    type :: rule_t
        integer :: nlocal, ncoord, nq
    end type
contains
    subroutine caller_single(Xc, rule, req)
        real, intent(in) :: Xc(:,:)
        type(rule_t), intent(in) :: rule
        logical, intent(in) :: req
        real, allocatable, target :: dg_eta(:,:,:)
        if (req) allocate(dg_eta(rule%nlocal, rule%ncoord, rule%nlocal))
        call evaluate_single(Xc, rule, req, dg_eta)
        if (req) then
            if (any(abs(dg_eta - 2.0) > 1e-6)) error stop 1
        end if
    end subroutine

    subroutine evaluate_single(Xc, rule, expect_present, dgradient_dlogWc)
        real, intent(in) :: Xc(:,:)
        type(rule_t), intent(in) :: rule
        logical, intent(in) :: expect_present
        real, target, optional, intent(out) :: dgradient_dlogWc(rule%nlocal, rule%ncoord, rule%nlocal, rule%nq)
        if (present(dgradient_dlogWc) .neqv. expect_present) error stop 10
        if (present(dgradient_dlogWc)) then
            dgradient_dlogWc = 2.0
        end if
    end subroutine

    subroutine caller_ranks(Xc, rule, req)
        real, intent(in) :: Xc(:,:)
        type(rule_t), intent(in) :: rule
        logical, intent(in) :: req
        real, allocatable, target :: r1(:)
        real, allocatable, target :: r4(:,:,:,:)
        real, allocatable, target :: r5(:,:,:,:,:)
        if (req) then
            allocate(r1(rule%nlocal * rule%ncoord * rule%nlocal * rule%nq))
            allocate(r4(rule%nlocal, rule%ncoord, rule%nlocal, rule%nq))
            allocate(r5(rule%nlocal, rule%ncoord, rule%nlocal, rule%nq, 1))
        end if
        call evaluate_ranks(Xc, rule, req, r1, r4, r5)
        if (req) then
            if (any(abs(r1 - 3.0) > 1e-6)) error stop 2
            if (any(abs(r4 - 4.0) > 1e-6)) error stop 3
            if (any(abs(r5 - 5.0) > 1e-6)) error stop 4
        end if
    end subroutine

    subroutine evaluate_ranks(Xc, rule, expect_present, d1, d2, d3)
        real, intent(in) :: Xc(:,:)
        type(rule_t), intent(in) :: rule
        logical, intent(in) :: expect_present
        real, target, optional, intent(out) :: d1(rule%nlocal, rule%ncoord, rule%nlocal, rule%nq)
        real, target, optional, intent(out) :: d2(rule%nlocal, rule%ncoord, rule%nlocal, rule%nq)
        real, target, optional, intent(out) :: d3(rule%nlocal, rule%ncoord, rule%nlocal, rule%nq)
        if (present(d1) .neqv. expect_present) error stop 11
        if (present(d2) .neqv. expect_present) error stop 12
        if (present(d3) .neqv. expect_present) error stop 13
        if (present(d1)) d1 = 3.0
        if (present(d2)) d2 = 4.0
        if (present(d3)) d3 = 5.0
    end subroutine
end module

program optional_23
    use optional_23_mod
    implicit none
    real :: Xc(2, 2)
    type(rule_t) :: rule
    Xc = 0.0
    rule%nlocal = 2
    rule%ncoord = 1
    rule%nq = 1
    call caller_single(Xc, rule, .false.)
    call caller_single(Xc, rule, .true.)
    call caller_ranks(Xc, rule, .false.)
    call caller_ranks(Xc, rule, .true.)
    print *, "PASS"
end program
