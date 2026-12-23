! %re and %im part-refs on complex arrays: assumed-shape, allocatable,
! fixed-size, array sections, derived-type components, rank-1 and rank-2,
! on both RHS (passed to intrinsics and user procedures) and LHS.
module complex_52_mod
    use iso_fortran_env, only: r4 => real32, r8 => real64
    implicit none

    type :: mat_t
        complex(r8), allocatable :: k(:)
        complex(r8), allocatable :: values(:)
    end type

contains

    real(r4) function my_norm2_c4(a)
        complex(r4), intent(in) :: a(:)
        my_norm2_c4 = sqrt(norm2(a%re)**2 + norm2(a%im)**2)
    end function

    real(r8) function my_norm2_c8(a)
        complex(r8), intent(in) :: a(:)
        my_norm2_c8 = sqrt(norm2(a%re)**2 + norm2(a%im)**2)
    end function

    function scale_vec(x) result(y)
        real(r8), intent(in) :: x(:)
        real(r8) :: y(size(x))
        y = x
    end function

    subroutine copy_vec(x, y)
        real(r8), intent(in) :: x(:)
        real(r8), intent(out) :: y(:)
        y = x
    end subroutine

    subroutine compute_b(efield, bfield)
        complex(r8), intent(in) :: efield(:)
        complex(r8), intent(out) :: bfield(:)
        bfield%re = 1.0_r8 * scale_vec(efield%im)
        bfield%im = -scale_vec(efield%re)
    end subroutine

    subroutine compute_b_sub(efield, bfield)
        complex(r8), intent(in) :: efield(:)
        complex(r8), intent(out) :: bfield(:)
        call copy_vec(efield%im, bfield%re)
        bfield%im = -scale_vec(efield%re)
    end subroutine

    subroutine fill_rank2(x, avg_efield)
        real(r8), intent(in) :: x(:, :)
        complex(r8), intent(out) :: avg_efield(:, :)
        avg_efield%re = x
        avg_efield%im = 2.0_r8 * x
    end subroutine

    subroutine check_rank2_norm(a, expected_re, expected_im)
        complex(r8), intent(in) :: a(:, :)
        real(r8), intent(in) :: expected_re, expected_im
        if (abs(norm2(a%re) - expected_re) > 1e-12_r8) error stop 21
        if (abs(norm2(a%im) - expected_im) > 1e-12_r8) error stop 22
    end subroutine

    subroutine check_runtime_alloc(n)
        integer, intent(in) :: n
        complex(r8), allocatable :: z(:)
        integer :: i
        allocate(z(n))
        do i = 1, n
            z(i) = cmplx(real(i, r8), real(2 * i, r8), kind=r8)
        end do
        if (abs(norm2(z%re) - sqrt(14.0_r8)) > 1e-12_r8) error stop 31
        if (abs(norm2(z%im) - sqrt(56.0_r8)) > 1e-12_r8) error stop 32
    end subroutine

    subroutine check_non_one_lbound(a)
        complex(r8), intent(in) :: a(0:)
        if (lbound(a%re, 1) /= 1) error stop 41
        if (lbound(a%im, 1) /= 1) error stop 42
        if (abs(norm2(a%re) - sqrt(14.0_r8)) > 1e-12_r8) error stop 43
        if (abs(norm2(a%im) - sqrt(1400.0_r8)) > 1e-12_r8) error stop 44
    end subroutine

end module complex_52_mod

program complex_52
    use iso_fortran_env, only: r4 => real32, r8 => real64
    use complex_52_mod
    implicit none

    type(mat_t) :: m
    complex(r4) :: c4(3)
    complex(r8) :: c8(3), b8(3), mat2(2, 3), c0(0:2)
    real(r8) :: vals(3), out(2, 2, 3), r2(2, 3)

    c4 = [(3.0_r4, 4.0_r4), (0.0_r4, 0.0_r4), (0.0_r4, 0.0_r4)]
    c8 = [(3.0_r8, 4.0_r8), (6.0_r8, 8.0_r8), (0.0_r8, 0.0_r8)]
    if (abs(my_norm2_c4(c4) - 5.0_r4) > 1e-5_r4) error stop 1
    if (abs(my_norm2_c8(c8) - sqrt(125.0_r8)) > 1e-12_r8) error stop 2

    ! Fixed-size %re/%im RHS and LHS
    if (abs(norm2(c4%re) - 3.0_r4) > 1e-5_r4) error stop 3
    if (abs(norm2(c4%im) - 4.0_r4) > 1e-5_r4) error stop 4
    b8 = (0.0_r8, 0.0_r8)
    b8%re = c8%re
    b8%im = c8%im
    if (any(abs(real(b8, r8) - [3.0_r8, 6.0_r8, 0.0_r8]) > 1e-12_r8)) error stop 5
    if (any(abs(aimag(b8) - [4.0_r8, 8.0_r8, 0.0_r8]) > 1e-12_r8)) error stop 6

    ! Derived-type allocatable component section LHS and whole-array RHS
    allocate(m%k(3), m%values(3))
    vals = [1.0_r8, 2.0_r8, 3.0_r8]
    m%k(:)%re = 2.0_r8 * vals
    m%k(:)%im = 3.0_r8 * vals
    if (any(abs(real(m%k, r8) - 2.0_r8 * vals) > 1e-12_r8)) error stop 7
    if (any(abs(aimag(m%k) - 3.0_r8 * vals) > 1e-12_r8)) error stop 8

    m%values = c8
    out = 0.0_r8
    out(1, 1, :) = m%values%re
    out(2, 1, :) = m%values%im
    if (any(abs(out(1, 1, :) - [3.0_r8, 6.0_r8, 0.0_r8]) > 1e-12_r8)) error stop 9
    if (any(abs(out(2, 1, :) - [4.0_r8, 8.0_r8, 0.0_r8]) > 1e-12_r8)) error stop 10

    ! Assumed-shape %re/%im passed to user function/subroutine and assigned
    call compute_b(c8, b8)
    if (any(abs(real(b8, r8) - [4.0_r8, 8.0_r8, 0.0_r8]) > 1e-12_r8)) error stop 11
    if (any(abs(aimag(b8) + [3.0_r8, 6.0_r8, 0.0_r8]) > 1e-12_r8)) error stop 12

    b8 = (0.0_r8, 0.0_r8)
    call compute_b_sub(c8, b8)
    if (any(abs(real(b8, r8) - [4.0_r8, 8.0_r8, 0.0_r8]) > 1e-12_r8)) error stop 13
    if (any(abs(aimag(b8) + [3.0_r8, 6.0_r8, 0.0_r8]) > 1e-12_r8)) error stop 14

    ! Rank-2 complex array %re/%im LHS and RHS
    r2 = reshape([1.0_r8, 2.0_r8, 3.0_r8, 4.0_r8, 5.0_r8, 6.0_r8], [2, 3])
    call fill_rank2(r2, mat2)
    if (any(abs(real(mat2, r8) - r2) > 1e-12_r8)) error stop 15
    if (any(abs(aimag(mat2) - 2.0_r8 * r2) > 1e-12_r8)) error stop 16
    call check_rank2_norm(mat2, norm2(r2), 2.0_r8 * norm2(r2))

    ! Runtime-sized allocatable promoted to PointerArray under --fast
    call check_runtime_alloc(3)

    ! Non-1 lower bound assumed-shape complex array
    c0(0) = (1.0_r8, 10.0_r8)
    c0(1) = (2.0_r8, 20.0_r8)
    c0(2) = (3.0_r8, 30.0_r8)
    call check_non_one_lbound(c0)

    print *, "ok"
end program complex_52
