module entry_42_mod
    implicit none
    type :: inner_t
        integer :: m
    end type
    type :: params_t
        integer :: n
        type(inner_t) :: inner
        real(8), allocatable :: buf(:)
    end type
end module

! External subroutine with an ENTRY point that omits a derived-type dummy
! whose plain scalar components appear in explicit-shape dummy array bounds.
subroutine entry_42_compute(p, a, mat, was_first)
    use entry_42_mod, only: params_t
    implicit none
    type(params_t), intent(inout) :: p
    real(8), intent(inout) :: a(p%n)
    real(8), intent(inout) :: mat(3, p%inner%m)
    logical, intent(out) :: was_first
    logical, save :: first_call = .true.
    integer :: i

    was_first = first_call
    first_call = .false.
    do i = 1, p%n
        a(i) = real(i, 8) * 10.0d0
    end do
    mat(1, 1) = 42.0d0
    mat(3, p%inner%m) = 99.0d0
    return

    entry entry_42_reset()
    first_call = .true.
end subroutine

! Main subroutine omits the derived-type dummy `p` and the array `w(p%n)`,
! which are dummy arguments of the ENTRY point `entry_42_fill`.
subroutine entry_42_bump(k)
    use entry_42_mod, only: params_t
    implicit none
    integer, intent(inout) :: k
    type(params_t), intent(in) :: p
    integer, intent(inout) :: w(p%n)
    k = k + 1
    return

    entry entry_42_fill(p, w)
    w = 7
end subroutine

program entry_42
    use entry_42_mod, only: params_t
    implicit none
    type(params_t) :: p
    real(8) :: a(4), mat(3, 2)
    integer :: k, w(3)
    logical :: was_first

    p%n = 4
    p%inner%m = 2
    a = 0.0d0
    mat = 0.0d0

    call entry_42_compute(p, a, mat, was_first)
    if (.not. was_first) error stop 1
    if (abs(a(1) - 10.0d0) > 1.0d-12) error stop 2
    if (abs(a(4) - 40.0d0) > 1.0d-12) error stop 3
    if (abs(mat(1, 1) - 42.0d0) > 1.0d-12) error stop 4
    if (abs(mat(3, 2) - 99.0d0) > 1.0d-12) error stop 5

    call entry_42_compute(p, a, mat, was_first)
    if (was_first) error stop 6

    call entry_42_reset()
    call entry_42_compute(p, a, mat, was_first)
    if (.not. was_first) error stop 7

    k = 10
    call entry_42_bump(k)
    if (k /= 11) error stop 8

    p%n = 3
    w = 0
    call entry_42_fill(p, w)
    if (any(w /= 7)) error stop 9

    print *, "OK"
end program
