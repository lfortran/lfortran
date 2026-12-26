module array_op_17_defs
    implicit none
    integer, save :: n, m
end module array_op_17_defs

module array_op_17_mod
    use array_op_17_defs
    implicit none
    integer :: calls = 0
contains

    ! Array expressions with an operand that needs a temporary, whose bounds
    ! are those of dummy arguments that depend on variables of a module
    subroutine check(v, w, a, b)
        real(8), intent(in) :: v(n), w(m), a(n, m), b(m, n)
        real(8) :: d(m), e(n), c(n, n), t(m, n)
        real(8) :: f
        integer :: i, j

        f = 2.0d0
        d = -matmul(v, a) / f
        do i = 1, m
            if (abs(d(i) + sum(v*a(:, i))/2) > 1.0d-12) error stop 1
        end do
        e = f * matmul(a, w)
        do i = 1, n
            if (abs(e(i) - 2*sum(a(i, :)*w)) > 1.0d-12) error stop 2
        end do
        c = 1.0d0 - matmul(a, b)
        do j = 1, n
            do i = 1, n
                if (abs(c(i, j) - (1 - sum(a(i, :)*b(:, j)))) > 1.0d-12) &
                    error stop 3
            end do
        end do
        t = f * transpose(a) + b
        do j = 1, n
            do i = 1, m
                if (abs(t(i, j) - (2*a(j, i) + b(i, j))) > 1.0d-12) &
                    error stop 4
            end do
        end do

        ! A scalar function is still called once for the whole array
        d = -matmul(v, a) * scale_factor()
        if (calls /= 1) error stop 5
        do i = 1, m
            if (abs(d(i) + 3*sum(v*a(:, i))) > 1.0d-12) error stop 6
        end do
    end subroutine check

    real(8) function scale_factor()
        calls = calls + 1
        scale_factor = 3.0d0
    end function scale_factor

end module array_op_17_mod

program array_op_17
    use array_op_17_defs, only: n, m
    use array_op_17_mod, only: check
    implicit none
    real(8) :: v(3), w(5), a(3, 5), b(5, 3)
    integer :: i, j
    n = 3
    m = 5
    v = [1.0d0, -2.0d0, 4.0d0]
    w = [(real(i, 8), i = 1, 5)]
    do j = 1, 5
        do i = 1, 3
            a(i, j) = i + 10*j
            b(j, i) = i - 3*j
        end do
    end do
    call check(v, w, a, b)
end program array_op_17
