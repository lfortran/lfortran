module legacy_array_sections_37_mod
    implicit none
    integer, parameter :: dp = kind(1.0d0)
    type :: rism_type
        integer :: nr, nsite
        real(dp), pointer :: hr(:,:) => null()
        real(dp), pointer :: gr(:,:) => null()
    end type rism_type
contains
    subroutine from_assumed_shape(nr, a, out_sum)
        integer, intent(in) :: nr
        real(dp), intent(in) :: a(:,:)
        real(dp), intent(out) :: out_sum
        call las37_site_sum(nr, a(1, 2), out_sum)
    end subroutine from_assumed_shape
end module legacy_array_sections_37_mod

subroutine las37_run_rism(rismt)
    use legacy_array_sections_37_mod, only: rism_type, dp
    implicit none
    type(rism_type), intent(inout) :: rismt
    integer :: isite, mr
    real(dp) :: res(2)

    do isite = 1, rismt%nsite
        call las37_site_sum(rismt%nr, rismt%hr(1, isite), res(isite))
    end do
    if (abs(res(1) - 6.0_dp) > 1.0e-12_dp) error stop 1
    if (abs(res(2) - 15.0_dp) > 1.0e-12_dp) error stop 2

    mr = rismt%nr * rismt%nsite
    call las37_copy_all(mr, rismt%hr(1, 1), rismt%gr(1, 1))
end subroutine las37_run_rism

subroutine las37_site_sum(nr, hr, s)
    use legacy_array_sections_37_mod, only: dp
    implicit none
    integer, intent(in) :: nr
    real(dp), intent(in) :: hr(1:*)
    real(dp), intent(out) :: s
    integer :: ir
    s = 0.0_dp
    do ir = 1, nr
        s = s + hr(ir)
    end do
end subroutine las37_site_sum

subroutine las37_copy_all(nr, hr, gr)
    use legacy_array_sections_37_mod, only: dp
    implicit none
    integer, intent(in) :: nr
    real(dp), intent(in) :: hr(nr)
    real(dp), intent(out) :: gr(nr)
    integer :: ir
    do ir = 1, nr
        gr(ir) = 2.0_dp * hr(ir)
    end do
end subroutine las37_copy_all

program legacy_array_sections_37
    use legacy_array_sections_37_mod, only: rism_type, dp, from_assumed_shape
    implicit none
    type(rism_type) :: rismt
    real(dp), pointer :: p(:,:)
    real(dp) :: arr(3, 2), s
    integer :: i

    rismt%nr = 3
    rismt%nsite = 2
    allocate(rismt%hr(3, 2), rismt%gr(3, 2))
    rismt%hr = reshape([(real(i, dp), i = 1, 6)], [3, 2])
    rismt%gr = 0.0_dp
    call las37_run_rism(rismt)
    if (any(abs(rismt%gr - 2.0_dp * rismt%hr) > 1.0e-12_dp)) error stop 3
    deallocate(rismt%hr, rismt%gr)

    allocate(p(3, 2))
    p = reshape([(real(i * 10, dp), i = 1, 6)], [3, 2])
    call las37_site_sum(3, p(1, 2), s)
    if (abs(s - 150.0_dp) > 1.0e-12_dp) error stop 4
    deallocate(p)

    arr = reshape([(real(i * 100, dp), i = 1, 6)], [3, 2])
    call from_assumed_shape(3, arr, s)
    if (abs(s - 1500.0_dp) > 1.0e-12_dp) error stop 5

    print *, "ok"
end program legacy_array_sections_37
