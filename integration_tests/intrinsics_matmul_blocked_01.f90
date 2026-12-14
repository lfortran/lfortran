program intrinsics_matmul_blocked_01
    implicit none
    call test_real8(0, 0, 0)
    call test_real8(1, 1, 1)
    call test_real8(3, 3, 3)
    call test_real8(4, 4, 4)
    call test_real8(5, 5, 5)
    call test_real8(7, 6, 9)
    call test_real8(13, 11, 17)
    call test_real8(16, 12, 8)
    call test_int4(7, 9, 6)
    call test_complex8(6, 5, 7)
    call test_mixed(5, 6, 5)
    print *, "ok"
contains
    subroutine test_real8(m, n, k)
        integer, intent(in) :: m, n, k
        real(8), allocatable :: a(:,:), b(:,:), at(:,:), bt(:,:)
        real(8), allocatable :: c(:,:), c_nt(:,:), c_tn(:,:), c_tt(:,:), ref(:,:)
        integer :: i, j, p
        allocate(a(m, k), b(k, n), at(k, m), bt(n, k))
        allocate(c(m, n), c_nt(m, n), c_tn(m, n), c_tt(m, n), ref(m, n))
        do j = 1, k
            do i = 1, m
                a(i, j) = real(i * 3 - j * 2, 8) * 0.25d0
                at(j, i) = a(i, j)
            end do
        end do
        do j = 1, n
            do i = 1, k
                b(i, j) = real(i + j * 5, 8) * 0.125d0
                bt(j, i) = b(i, j)
            end do
        end do
        c = matmul(a, b)
        c_nt = matmul(a, transpose(bt))
        c_tn = matmul(transpose(at), b)
        c_tt = matmul(transpose(at), transpose(bt))
        ref = 0.0d0
        do j = 1, n
            do p = 1, k
                do i = 1, m
                    ref(i, j) = ref(i, j) + a(i, p) * b(p, j)
                end do
            end do
        end do
        do j = 1, n
            do i = 1, m
                if (abs(c(i, j) - ref(i, j)) > 1.0d-12) error stop 1
                if (abs(c_nt(i, j) - ref(i, j)) > 1.0d-12) error stop 11
                if (abs(c_tn(i, j) - ref(i, j)) > 1.0d-12) error stop 12
                if (abs(c_tt(i, j) - ref(i, j)) > 1.0d-12) error stop 13
            end do
        end do
    end subroutine

    subroutine test_int4(m, n, k)
        integer, intent(in) :: m, n, k
        integer :: a(m, k), b(k, n), c(m, n), ref(m, n)
        integer :: i, j, p
        do j = 1, k
            do i = 1, m
                a(i, j) = i * 2 - j
            end do
        end do
        do j = 1, n
            do i = 1, k
                b(i, j) = i + 3 * j
            end do
        end do
        c = matmul(a, b)
        ref = 0
        do j = 1, n
            do p = 1, k
                do i = 1, m
                    ref(i, j) = ref(i, j) + a(i, p) * b(p, j)
                end do
            end do
        end do
        if (any(c /= ref)) error stop 2
    end subroutine

    subroutine test_complex8(m, n, k)
        integer, intent(in) :: m, n, k
        complex(8) :: a(m, k), b(k, n), c(m, n), ref(m, n)
        integer :: i, j, p
        do j = 1, k
            do i = 1, m
                a(i, j) = cmplx(real(i, 8), real(-j, 8), kind=8)
            end do
        end do
        do j = 1, n
            do i = 1, k
                b(i, j) = cmplx(real(j, 8), real(i, 8), kind=8)
            end do
        end do
        c = matmul(a, b)
        ref = (0.0d0, 0.0d0)
        do j = 1, n
            do p = 1, k
                do i = 1, m
                    ref(i, j) = ref(i, j) + a(i, p) * b(p, j)
                end do
            end do
        end do
        do j = 1, n
            do i = 1, m
                if (abs(c(i, j) - ref(i, j)) > 1.0d-12) error stop 3
            end do
        end do
    end subroutine

    subroutine test_mixed(m, n, k)
        integer, intent(in) :: m, n, k
        integer :: a(m, k)
        real(8) :: b(k, n), c(m, n), ref(m, n)
        integer :: i, j, p
        do j = 1, k
            do i = 1, m
                a(i, j) = i - j
            end do
        end do
        do j = 1, n
            do i = 1, k
                b(i, j) = real(i + j, 8) * 0.5d0
            end do
        end do
        c = matmul(a, b)
        ref = 0.0d0
        do j = 1, n
            do p = 1, k
                do i = 1, m
                    ref(i, j) = ref(i, j) + real(a(i, p), 8) * b(p, j)
                end do
            end do
        end do
        do j = 1, n
            do i = 1, m
                if (abs(c(i, j) - ref(i, j)) > 1.0d-12) error stop 4
            end do
        end do
    end subroutine
end program
