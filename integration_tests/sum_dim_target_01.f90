program sum_dim_target_01
    ! SUM over the last dimension, assigned to a target with fewer and with
    ! more elements than are computed in scalars, which the value may read
    implicit none
    type :: t
        real(8), allocatable :: x(:, :), v(:)
        integer, allocatable :: idx(:)
    end type
    type(t) :: a
    real(8), allocatable :: e(:), c(:), w(:, :)
    real(8) :: f(3), g(0:3)
    integer :: n, i, k

    do n = 0, 7
        allocate(a%x(n, 0:9), a%v(n), a%idx(-2:2), e(n), c(0:n), w(2, n))
        a%idx = [3, 0, 9, 3, 5]
        do k = 0, 9
            a%x(:, k) = [(i*0.5d0 - k*k, i = 1, n)]
        end do
        a%v = [(real(i, 8), i = 1, n)]

        call add(a%x(:, [3, 0, 9, 3, 5]), e)
        c = -1
        c(1:) = sum(a%x(:, a%idx), dim=2) / size(a%idx)
        if (any(abs(c(1:) - e/5) > 1d-12) .or. c(0) /= -1) error stop 1

        ! The value reads the target
        c(1:) = a%v
        c(1:) = c(1:) - sum(a%x(:, 2:8:3), dim=2) * 2
        call add(a%x(:, 2:8:3), e)
        if (any(abs(c(1:) - (a%v - 2*e)) > 1d-12)) error stop 2

        ! It reads other elements of the target
        c(1:) = a%v
        c(1:) = c(:n-1) + sum(a%x(:, 1:2), dim=2)
        call add(a%x(:, 1:2), e)
        if (n > 0) then
            if (abs(c(1) - (-1 + e(1))) > 1d-12) error stop 3
            if (any(abs(c(2:) - (a%v(:n-1) + e(2:))) > 1d-12)) error stop 4
        end if

        ! The operand of SUM is part of the target
        call add(a%x(:, 3:5), e)
        a%x(:, 4) = -sum(a%x(:, 3:5), dim=2)
        if (any(abs(a%x(:, 4) + e) > 1d-12)) error stop 5

        ! A target and an operand with strides
        w = 7
        w(2, n:1:-1) = sum(a%x(n:1:-1, 6:9), 2) + a%v(n:1:-1)
        call add(a%x(:, 6:9), e)
        if (any(abs(w(2, :) - (e + a%v)) > 1d-12) .or. any(w(1, :) /= 7)) error stop 6

        ! No elements to add
        a%v = sum(a%x(:, 5:4), dim=2)
        if (any(a%v /= 0)) error stop 7
        deallocate(a%x, a%v, a%idx, e, c, w)
    end do

    allocate(w(3, 4))
    w = reshape([(i*1.5d0, i = 1, 12)], [3, 4])
    f = 2
    f = f(1) * sum(w, dim=2)
    if (any(abs(f - 2*[33d0, 39d0, 45d0]) > 1d-12)) error stop 8
    f = [1, 2, 3]
    f = f / sum(w(:, [2, 2]), dim=2)
    if (any(abs(f - [1/12d0, 2/15d0, 3/18d0]) > 1d-12)) error stop 9
    g = 1
    g(1:) = sum(w(:, 1:4), dim=2)
    if (any(abs(g - [1d0, 33d0, 39d0, 45d0]) > 1d-12)) error stop 10
    print *, "ok"

contains

    subroutine add(x, s)
        real(8), intent(in) :: x(:, :)
        real(8), intent(out) :: s(:)
        integer :: k
        s = 0
        do k = 1, size(x, 2)
            s = s + x(:, k)
        end do
    end subroutine

end program
