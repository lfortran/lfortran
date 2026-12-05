program array_cast_inplace_01
    implicit none

    call test_pointer_4d_contiguous()
    call test_pointer_4d_strided()
    call test_allocatable_mixed_real()
    call test_allocatable_int_real8()
    print *, "ok"

contains

    subroutine test_pointer_4d_contiguous()
        real(4), target :: buf(2, 3, 2, 2)
        real(4), pointer :: a(:,:,:,:)
        real(8) :: corr, offset
        integer :: i, j, k, l
        real(4) :: expected

        do l = 1, 2
            do k = 1, 2
                do j = 1, 3
                    do i = 1, 2
                        buf(i, j, k, l) = real(i + 10*j + 100*k + 1000*l, 4)
                    end do
                end do
            end do
        end do

        a => buf
        corr = 1.5d0
        offset = 0.25d0

        a(:,:,:,:) = a(:,:,:,:) * corr
        a(:,:,:,:) = a(:,:,:,:) + offset

        do l = 1, 2
            do k = 1, 2
                do j = 1, 3
                    do i = 1, 2
                        expected = real(real(real(i + 10*j + 100*k + 1000*l, 4), 8) * corr, 4)
                        expected = real(real(expected, 8) + offset, 4)
                        if (abs(buf(i, j, k, l) - expected) > 1.0e-5_4) error stop 1
                    end do
                end do
            end do
        end do
    end subroutine

    subroutine test_pointer_4d_strided()
        real(4), target :: buf(4, 4, 4, 2)
        real(4), pointer :: a(:,:,:,:)
        real(8) :: corr, offset
        integer :: i, j, k, l
        real(4) :: orig, expected

        do l = 1, 2
            do k = 1, 4
                do j = 1, 4
                    do i = 1, 4
                        buf(i, j, k, l) = real(i + 5*j + 25*k + 125*l, 4)
                    end do
                end do
            end do
        end do

        a => buf(1:4:2, 2:4:2, 1:4:2, :)
        corr = 2.25d0
        offset = -3.5d0

        a(:,:,:,:) = a(:,:,:,:) * corr
        a(:,:,:,:) = a(:,:,:,:) + offset

        do l = 1, 2
            do k = 1, 4
                do j = 1, 4
                    do i = 1, 4
                        orig = real(i + 5*j + 25*k + 125*l, 4)
                        if (mod(i, 2) == 1 .and. mod(j, 2) == 0 .and. mod(k, 2) == 1) then
                            expected = real(real(orig, 8) * corr, 4)
                            expected = real(real(expected, 8) + offset, 4)
                        else
                            expected = orig
                        end if
                        if (abs(buf(i, j, k, l) - expected) > 1.0e-5_4) error stop 2
                    end do
                end do
            end do
        end do
    end subroutine

    subroutine test_allocatable_mixed_real()
        real(4), allocatable :: b(:,:)
        real(8), allocatable :: d_arr(:,:)
        integer :: i, j
        real(4) :: expected

        allocate(b(3, 4), d_arr(3, 4))
        do j = 1, 4
            do i = 1, 3
                b(i, j) = real(i * 2 + j, 4)
                d_arr(i, j) = real(i + j * 3, 8) * 0.5d0
            end do
        end do

        b = b * 2.5d0 + 1.0d0
        b(:,:) = b(:,:) * d_arr(:,:)

        do j = 1, 4
            do i = 1, 3
                expected = real(real(real(i * 2 + j, 4), 8) * 2.5d0 + 1.0d0, 4)
                expected = real(real(expected, 8) * d_arr(i, j), 4)
                if (abs(b(i, j) - expected) > 1.0e-5_4) error stop 3
            end do
        end do
    end subroutine

    subroutine test_allocatable_int_real8()
        integer(4), allocatable :: c(:)
        real(8), allocatable :: r(:)
        integer :: i, expected

        allocate(c(6), r(6))
        do i = 1, 6
            c(i) = i * 3
            r(i) = real(i, 8) * 1.5d0 + 0.25d0
        end do

        c = int(real(c, 8) * 2.5d0 + r, 4)

        do i = 1, 6
            expected = int(real(i * 3, 8) * 2.5d0 + (real(i, 8) * 1.5d0 + 0.25d0), 4)
            if (c(i) /= expected) error stop 4
        end do

        c = c * 0.5d0 + r
        do i = 1, 6
            expected = int(real(i * 3, 8) * 2.5d0 + (real(i, 8) * 1.5d0 + 0.25d0), 4)
            expected = int(real(expected, 8) * 0.5d0 + (real(i, 8) * 1.5d0 + 0.25d0), 4)
            if (c(i) /= expected) error stop 5
        end do
    end subroutine

end program
