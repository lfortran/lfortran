module arrays_folded_offset_01_m
    implicit none

    type :: spc_t
        real(8), pointer :: conc(:, :, :) => null()
    end type spc_t

    type :: entry_t
        integer :: key = 0
        real(8) :: val = 0.0d0
    end type entry_t

    type :: dict_t
        type(entry_t), allocatable :: items(:)
    end type dict_t

    type :: holder_t
        type(dict_t) :: d
    end type holder_t

contains

    subroutine check_section(s, expected_first, expected_last)
        real(8), intent(in) :: s(:, :)
        real(8), intent(in) :: expected_first, expected_last
        if (abs(s(1, 1) - expected_first) > 1.0d-12) error stop 101
        if (abs(s(size(s, 1), size(s, 2)) - expected_last) > 1.0d-12) error stop 102
    end subroutine check_section

    subroutine check_1d_assumed(x, lb_exp, n_exp)
        real(8), intent(in) :: x(:)
        integer, intent(in) :: lb_exp, n_exp
        integer :: i
        if (lbound(x, 1) /= 1) error stop 103
        if (size(x) /= n_exp) error stop 104
        do i = 1, n_exp
            if (abs(x(i) - real(lb_exp + i - 1, 8) * 3.0d0) > 1.0d-12) error stop 105
        end do
    end subroutine check_1d_assumed

end module arrays_folded_offset_01_m

program arrays_folded_offset_01
    use arrays_folded_offset_01_m
    implicit none

    ! 1. 1D and 3D allocatable & pointer arrays (1-based and non-1 lower bounds)
    real(8), allocatable, target :: a1(:), a1_neg(:), a1_zero(:)
    real(8), allocatable, target :: a3(:, :, :), a3_non1(:, :, :)
    real(8), pointer :: p1(:), p3(:, :, :)

    ! 2. Derived-type array of 3D pointers
    type(spc_t) :: spc(2)
    real(8), allocatable, target :: cbuf1(:, :, :), cbuf2(:, :, :)

    ! 3. Array sections & pointer bounds remapping
    real(8), allocatable, target :: mat(:, :)
    real(8), pointer :: pmat(:, :), psec(:, :)

    ! 4. reshape, move_alloc, nested derived-type deep-copy with 0-based allocatable struct array
    integer, allocatable :: src_1d(:), r2(:, :), moved_from(:), moved_to(:)
    type(holder_t) :: h1, h2

    ! 5. Complex %re and %im views on complex arrays (1-based and non-1 lower bounds)
    complex(8), allocatable :: z1(:), z2(:, :)

    integer :: i, j, k, l
    real(8) :: acc, expected

    ! --- Test 1: 1D allocatable and pointer with 1-based, negative, and 0-based bounds ---
    allocate(a1(1:6))
    allocate(a1_neg(-3:4))
    allocate(a1_zero(0:9))
    do i = 1, 6
        a1(i) = real(i * 2, 8)
    end do
    do i = -3, 4
        a1_neg(i) = real(i, 8) * 3.0d0
    end do
    do i = 0, 9
        a1_zero(i) = real(i + 10, 8)
    end do
    if (abs(a1(1) - 2.0d0) > 1.0d-12 .or. abs(a1(6) - 12.0d0) > 1.0d-12) error stop 1
    if (abs(a1_neg(-3) + 9.0d0) > 1.0d-12 .or. abs(a1_neg(4) - 12.0d0) > 1.0d-12) error stop 2
    if (abs(a1_zero(0) - 10.0d0) > 1.0d-12 .or. abs(a1_zero(9) - 19.0d0) > 1.0d-12) error stop 3

    call check_1d_assumed(a1_neg, -3, 8)

    p1 => a1_neg
    do i = -3, 4
        if (abs(p1(i) - real(i, 8) * 3.0d0) > 1.0d-12) error stop 4
    end do

    ! --- Test 1b: 3D allocatable and pointer with 1-based and non-1 lower bounds ---
    allocate(a3(1:3, 1:4, 1:2))
    allocate(a3_non1(-3:0, 0:2, 2:5))
    do l = 1, 2
        do j = 1, 4
            do i = 1, 3
                a3(i, j, l) = real(100 * l + 10 * j + i, 8)
            end do
        end do
    end do
    do l = 2, 5
        do j = 0, 2
            do i = -3, 0
                a3_non1(i, j, l) = real(100 * l + 10 * j + i, 8)
            end do
        end do
    end do
    p3 => a3_non1
    do l = 2, 5
        do j = 0, 2
            do i = -3, 0
                expected = real(100 * l + 10 * j + i, 8)
                if (abs(a3_non1(i, j, l) - expected) > 1.0d-12) error stop 5
                if (abs(p3(i, j, l) - expected) > 1.0d-12) error stop 6
            end do
        end do
    end do

    ! --- Test 2: Derived-type array of 3D pointers: spc(k)%conc(i, j, l) ---
    allocate(cbuf1(2:4, 0:2, -1:1))
    allocate(cbuf2(1:3, 1:3, 1:3))
    do l = -1, 1
        do j = 0, 2
            do i = 2, 4
                cbuf1(i, j, l) = real(i * 100 + j * 10 + l, 8)
            end do
        end do
    end do
    do l = 1, 3
        do j = 1, 3
            do i = 1, 3
                cbuf2(i, j, l) = real(i * 1000 + j * 100 + l, 8)
            end do
        end do
    end do
    spc(1)%conc => cbuf1
    spc(2)%conc => cbuf2
    acc = 0.0d0
    do k = 1, 2
        do l = lbound(spc(k)%conc, 3), ubound(spc(k)%conc, 3)
            do j = lbound(spc(k)%conc, 2), ubound(spc(k)%conc, 2)
                do i = lbound(spc(k)%conc, 1), ubound(spc(k)%conc, 1)
                    if (k == 1) then
                        expected = real(i * 100 + j * 10 + l, 8)
                    else
                        expected = real(i * 1000 + j * 100 + l, 8)
                    end if
                    if (abs(spc(k)%conc(i, j, l) - expected) > 1.0d-12) error stop 7
                    acc = acc + spc(k)%conc(i, j, l)
                end do
            end do
        end do
    end do
    if (acc <= 0.0d0) error stop 8

    ! --- Test 3: Array sections and pointer bounds remapping ---
    allocate(mat(1:6, 1:4))
    do j = 1, 4
        do i = 1, 6
            mat(i, j) = real(10 * j + i, 8)
        end do
    end do
    call check_section(mat(2:5:2, 1:4), 12.0d0, 44.0d0)

    psec => mat(2:5:2, 2:4)
    if (abs(psec(1, 1) - 22.0d0) > 1.0d-12) error stop 9
    if (abs(psec(2, 3) - 44.0d0) > 1.0d-12) error stop 10

    ! Pointer bounds remapping on a contiguous 4x4 target
    deallocate(mat)
    allocate(mat(1:4, 1:4))
    do j = 1, 4
        do i = 1, 4
            mat(i, j) = real(10 * j + i, 8)
        end do
    end do
    pmat(0:3, -1:2) => mat
    do j = -1, 2
        do i = 0, 3
            expected = real(10 * (j + 2) + (i + 1), 8)
            if (abs(pmat(i, j) - expected) > 1.0d-12) error stop 11
        end do
    end do

    ! --- Test 4: reshape, move_alloc, nested derived-type deep-copy with 0-based allocatable struct array ---
    allocate(src_1d(12))
    do i = 1, 12
        src_1d(i) = i * 7
    end do
    allocate(r2(3, 4))
    r2 = reshape(src_1d, [3, 4])
    do j = 1, 4
        do i = 1, 3
            if (r2(i, j) /= ((j - 1) * 3 + i) * 7) error stop 12
        end do
    end do

    allocate(moved_from(-2:3))
    do i = -2, 3
        moved_from(i) = i * 11
    end do
    call move_alloc(moved_from, moved_to)
    if (allocated(moved_from)) error stop 13
    if (.not. allocated(moved_to)) error stop 14
    if (lbound(moved_to, 1) /= -2 .or. ubound(moved_to, 1) /= 3) error stop 15
    do i = -2, 3
        if (moved_to(i) /= i * 11) error stop 16
    end do

    allocate(h1%d%items(0:4))
    do i = 0, 4
        h1%d%items(i)%key = i + 100
        h1%d%items(i)%val = real(i, 8) * 2.5d0
    end do
    h2 = h1
    ! Mutate h1 to ensure deep copy
    h1%d%items(0)%key = -999
    h1%d%items(4)%val = -1.0d0
    if (lbound(h2%d%items, 1) /= 0 .or. ubound(h2%d%items, 1) /= 4) error stop 17
    do i = 0, 4
        if (h2%d%items(i)%key /= i + 100) error stop 18
        if (abs(h2%d%items(i)%val - real(i, 8) * 2.5d0) > 1.0d-12) error stop 19
    end do

    ! --- Test 5: Complex %re and %im views on complex arrays ---
    allocate(z1(-2:3))
    do i = -2, 3
        z1(i) = cmplx(real(i, 8) * 1.5d0, real(i, 8) * 2.5d0 + 0.25d0, kind=8)
    end do
    do i = -2, 3
        if (abs(z1(i)%re - real(i, 8) * 1.5d0) > 1.0d-12) error stop 20
        if (abs(z1(i)%im - (real(i, 8) * 2.5d0 + 0.25d0)) > 1.0d-12) error stop 21
    end do
    z1%re = z1%re + 1.0d0
    z1%im = z1%im - 0.25d0
    do i = -2, 3
        if (abs(z1(i)%re - (real(i, 8) * 1.5d0 + 1.0d0)) > 1.0d-12) error stop 22
        if (abs(z1(i)%im - real(i, 8) * 2.5d0) > 1.0d-12) error stop 23
    end do

    allocate(z2(1:3, 1:3))
    do j = 1, 3
        do i = 1, 3
            z2(i, j) = cmplx(real(10 * j + i, 8), real(-(10 * j + i), 8), kind=8)
        end do
    end do
    if (abs(sum(z2%re) - sum(real(z2))) > 1.0d-12) error stop 24
    if (abs(sum(z2%im) - sum(aimag(z2))) > 1.0d-12) error stop 25

    print *, "PASS"
end program arrays_folded_offset_01
