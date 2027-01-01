program matmul_19
    implicit none

    real :: a(2, 1), e22(2, 2), c22(2, 2), e11(1, 1), c11(1, 1)
    real :: x(2, 3), y(4, 3), e24(2, 4), c24(2, 4), expected24(2, 4)
    real :: p(3, 2), q(3, 4), r(4, 3)
    real :: u(3, 1), v(3, 1), e33(3, 3), c33(3, 3), expected33(3, 3)
    integer :: i, j

    ! 1. matmul(a, transpose(a)) as right operand (overload 4: A * B^T)
    a = reshape([2.0, 3.0], [2, 1])
    e22 = 1.0
    c22 = e22 + matmul(a, transpose(a))
    if (any(abs(c22 - reshape([5.0, 7.0, 7.0, 10.0], [2, 2])) > 1.0e-6)) error stop 1

    ! 2. matmul(a, transpose(a)) as left operand (overload 4: A * B^T)
    c22 = 0.0
    c22 = matmul(a, transpose(a)) + e22
    if (any(abs(c22 - reshape([5.0, 7.0, 7.0, 10.0], [2, 2])) > 1.0e-6)) error stop 2

    ! 3. Rectangular distinct operands: A * B^T (overload 4)
    x = reshape([1.0, 2.0, 3.0, 4.0, 5.0, 6.0], [2, 3])
    y = reshape([1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0, 8.0, 9.0, 10.0, 11.0, 12.0], [4, 3])
    e24 = 1.0
    c24 = e24 + matmul(x, transpose(y))
    expected24 = reshape([62.0, 77.0, 71.0, 89.0, 80.0, 101.0, 89.0, 113.0], [2, 4])
    if (any(abs(c24 - expected24) > 1.0e-6)) error stop 3

    ! 4. matmul(transpose(a), a) (overload 5: A^T * B)
    e11 = 1.0
    c11 = e11 + matmul(transpose(a), a)
    if (abs(c11(1, 1) - 14.0) > 1.0e-6) error stop 4

    ! 5. Rectangular distinct operands: A^T * B (overload 5)
    p = reshape([1.0, 2.0, 3.0, 4.0, 5.0, 6.0], [3, 2])
    do j = 1, 4
        q(:, j) = real(j)
    end do
    c24 = e24 + matmul(transpose(p), q)
    expected24 = reshape([7.0, 16.0, 13.0, 31.0, 19.0, 46.0, 25.0, 61.0], [2, 4])
    if (any(abs(c24 - expected24) > 1.0e-6)) error stop 5

    ! 6. Rectangular distinct operands: A^T * B^T (overload 6)
    do j = 1, 4
        r(j, :) = real(j)
    end do
    c24 = matmul(transpose(p), transpose(r)) + e24
    if (any(abs(c24 - expected24) > 1.0e-6)) error stop 6

    ! 7. Chained array expression with multiple matmul(..., transpose(...))
    u = reshape([1.0, 2.0, 3.0], [3, 1])
    v = reshape([2.0, 1.0, 0.0], [3, 1])
    e33 = 20.0
    c33 = 0.5 * (e33 - matmul(u, transpose(u)) - matmul(v, transpose(v)))
    do j = 1, 3
        do i = 1, 3
            expected33(i, j) = 0.5 * (20.0 - u(i, 1) * u(j, 1) - v(i, 1) * v(j, 1))
        end do
    end do
    if (any(abs(c33 - expected33) > 1.0e-6)) error stop 7

    ! 8. Allocatable runtime-sized arrays (all three fused transpose overloads)
    call test_allocatable(2, 3, 4)

    print *, "ok"
contains

    subroutine test_allocatable(m, k, n)
        integer, intent(in) :: m, k, n
        real, allocatable :: ma(:, :), mb(:, :), mbt(:, :), mat(:, :)
        real, allocatable :: e(:, :), res(:, :)

        allocate(ma(m, k), mb(k, n), mbt(n, k), mat(k, m), e(m, n), res(m, n))
        ma = 2.0
        mb = 3.0
        mbt = 3.0
        mat = 2.0
        e = 1.0

        res = e + matmul(ma, transpose(mbt))
        if (any(abs(res - (1.0 + 6.0 * real(k))) > 1.0e-6)) error stop 8

        res = matmul(transpose(mat), mb) + e
        if (any(abs(res - (1.0 + 6.0 * real(k))) > 1.0e-6)) error stop 9

        res = e + matmul(transpose(mat), transpose(mbt))
        if (any(abs(res - (1.0 + 6.0 * real(k))) > 1.0e-6)) error stop 10
    end subroutine test_allocatable

end program matmul_19
