program arrays_disjoint_pointer_01
    implicit none

    type :: arr3d_box_t
        real(8), pointer :: val(:,:,:) => null()
    end type

    type :: item_t
        real(8), pointer :: data_1d(:) => null()
        real(8), pointer :: src_1d(:) => null()
        real(8), pointer :: data_2d(:,:) => null()
        real(8), pointer :: src_2d(:,:) => null()
        real(8), pointer :: data_3d(:,:,:) => null()
        real(8), pointer :: src_3d(:,:,:) => null()
        type(arr3d_box_t) :: box
    end type

    call test_disjoint_components()
    call test_direct_copy()
    call test_overlapping_shifted_slices()
    call test_negative_stride_slices()
    call test_empty_slices()
    call test_interleaved_strided_slices()
    call test_real_complex_aliasing()
    print *, "ok"

contains

    subroutine update_3d_item(item, fact)
        type(item_t), intent(inout) :: item
        real(8), intent(in) :: fact
        item%data_3d = item%data_3d + item%src_3d
        item%box%val = item%box%val + item%src_3d * fact
    end subroutine

    subroutine test_disjoint_components()
        type(item_t) :: item
        real(8), target :: a1(6), b1(6)
        real(8), target :: a2(3, 4), b2(3, 4)
        real(8), target :: a3(2, 3, 4), b3(2, 3, 4), c3(2, 3, 4)
        integer :: i, j, k

        do i = 1, 6
            a1(i) = real(i, 8)
            b1(i) = real(10 * i, 8)
        end do
        item%data_1d => a1
        item%src_1d => b1
        item%data_1d = item%data_1d + item%src_1d
        do i = 1, 6
            if (abs(a1(i) - real(11 * i, 8)) > 1.0d-12) error stop 1
        end do

        do j = 1, 4
            do i = 1, 3
                a2(i, j) = real(i + 10 * j, 8)
                b2(i, j) = real(2 * i - j, 8)
            end do
        end do
        item%data_2d => a2
        item%src_2d => b2
        item%data_2d = item%data_2d + item%src_2d
        do j = 1, 4
            do i = 1, 3
                if (abs(a2(i, j) - real(3 * i + 9 * j, 8)) > 1.0d-12) error stop 2
            end do
        end do

        do k = 1, 4
            do j = 1, 3
                do i = 1, 2
                    a3(i, j, k) = real(i + 10 * j + 100 * k, 8)
                    b3(i, j, k) = real(i + j + k, 8)
                    c3(i, j, k) = real(1000 - i - j - k, 8)
                end do
            end do
        end do
        item%data_3d => a3
        item%src_3d => b3
        item%box%val => c3
        call update_3d_item(item, 2.5d0)
        do k = 1, 4
            do j = 1, 3
                do i = 1, 2
                    if (abs(a3(i, j, k) - real(2 * i + 11 * j + 101 * k, 8)) > 1.0d-12) error stop 3
                    if (abs(c3(i, j, k) - (real(1000 - i - j - k, 8) + 2.5d0 * real(i + j + k, 8))) > 1.0d-12) error stop 4
                end do
            end do
        end do
    end subroutine

    subroutine test_direct_copy()
        real(8), target :: a(8), b(8), expected(8)
        real(8), pointer :: p(:), q(:)
        integer :: i

        do i = 1, 8
            a(i) = real(i, 8)
            b(i) = real(100 + i, 8)
        end do
        p => a
        q => b
        p = q
        do i = 1, 8
            if (abs(a(i) - real(100 + i, 8)) > 1.0d-12) error stop 10
        end do

        ! Disjoint direct copy via struct pointer components
        do i = 1, 8
            a(i) = real(i, 8)
            b(i) = real(200 + i, 8)
        end do
        block
            type(item_t) :: item
            item%data_1d => a
            item%src_1d => b
            item%data_1d = item%src_1d
        end block
        do i = 1, 8
            if (abs(a(i) - real(200 + i, 8)) > 1.0d-12) error stop 11
        end do
    end subroutine

    subroutine test_overlapping_shifted_slices()
        real(8), target :: a(8), expected(8)
        real(8), pointer :: p(:), q(:)
        integer :: i

        ! Forward-shifted overlap: p => a(2:8), q => a(1:7), p = p + q
        do i = 1, 8
            a(i) = real(i, 8)
        end do
        expected(1) = 1.0d0
        do i = 2, 8
            expected(i) = real(i + (i - 1), 8)
        end do
        p => a(2:8)
        q => a(1:7)
        p = p + q
        do i = 1, 8
            if (abs(a(i) - expected(i)) > 1.0d-12) error stop 20
        end do

        ! Backward-shifted overlap: q => a(1:7), p => a(2:8), q = q + p
        do i = 1, 8
            a(i) = real(i, 8)
        end do
        do i = 1, 7
            expected(i) = real(i + (i + 1), 8)
        end do
        expected(8) = 8.0d0
        p => a(2:8)
        q => a(1:7)
        q = q + p
        do i = 1, 8
            if (abs(a(i) - expected(i)) > 1.0d-12) error stop 21
        end do
    end subroutine

    subroutine test_negative_stride_slices()
        real(8), target :: a(6), expected(6)
        real(8), target :: m(3, 3), m_orig(3, 3)
        real(8), pointer :: p(:), q(:)
        real(8), pointer :: p2(:,:), q2(:,:)
        integer :: i, j

        ! 1D reversed self-overlap: p => a(6:1:-1), q => a(1:6)
        do i = 1, 6
            a(i) = real(i * i, 8)
        end do
        do i = 1, 6
            expected(7 - i) = real((7 - i)**2 + i**2, 8)
        end do
        p => a(6:1:-1)
        q => a(1:6)
        p = p + q
        do i = 1, 6
            if (abs(a(i) - expected(i)) > 1.0d-12) error stop 30
        end do

        ! 2D negative-stride overlap
        do j = 1, 3
            do i = 1, 3
                m(i, j) = real(i + 10 * j, 8)
                m_orig(i, j) = m(i, j)
            end do
        end do
        p2 => m(3:1:-1, 3:1:-1)
        q2 => m(1:3, 1:3)
        p2 = p2 + q2
        do j = 1, 3
            do i = 1, 3
                if (abs(m(4 - i, 4 - j) - (m_orig(4 - i, 4 - j) + m_orig(i, j))) > 1.0d-12) error stop 32
            end do
        end do
    end subroutine

    subroutine test_empty_slices()
        real(8), target :: a(6), b(6)
        real(8), target :: a2(3, 3), b2(3, 3)
        real(8), pointer :: p(:), q(:)
        real(8), pointer :: p2(:,:), q2(:,:)
        integer :: i, j

        a = 7.0d0
        b = 3.0d0
        p => a(5:2)
        q => b(5:2)
        p = p + q
        do i = 1, 6
            if (abs(a(i) - 7.0d0) > 1.0d-12) error stop 40
        end do

        a2 = 5.0d0
        b2 = 2.0d0
        p2 => a2(3:1, 1:2)
        q2 => b2(3:1, 1:2)
        p2 = p2 + q2
        do j = 1, 3
            do i = 1, 3
                if (abs(a2(i, j) - 5.0d0) > 1.0d-12) error stop 41
            end do
        end do
    end subroutine

    subroutine test_interleaved_strided_slices()
        real(8), target :: a(8)
        real(8), pointer :: p(:), q(:)
        integer :: i

        do i = 1, 8
            a(i) = real(i, 8)
        end do
        p => a(1:7:2)
        q => a(2:8:2)
        p = p + q
        do i = 1, 4
            if (abs(a(2 * i - 1) - real((2 * i - 1) + (2 * i), 8)) > 1.0d-12) error stop 50
            if (abs(a(2 * i) - real(2 * i, 8)) > 1.0d-12) error stop 51
        end do
    end subroutine

    subroutine test_real_complex_aliasing()
        complex(8), target :: c(5)
        real(8), pointer :: pr(:)
        complex(8), pointer :: pc(:)
        integer :: i

        do i = 1, 5
            c(i) = cmplx(real(i, 8), real(10 * i, 8), kind=8)
        end do
        ! pr aliases c%re while pc points to c: bounding boxes overlap
        pr => c%re
        pc => c
        pr = pr + real(pc, kind=8)
        do i = 1, 5
            if (abs(real(c(i), 8) - real(2 * i, 8)) > 1.0d-12) error stop 61
            if (abs(aimag(c(i)) - real(10 * i, 8)) > 1.0d-12) error stop 62
        end do
    end subroutine

end program
