module m_arrays_op_39
    implicit none
    integer, parameter :: dp = kind(1.0d0)

    type :: projected_quad
        real(dp) :: u(3), v(3), uv(3)
    end type projected_quad

contains

    pure real(dp) function cross2(a, b) result(res)
        real(dp), intent(in) :: a(2), b(2)
        res = a(1) * b(2) - a(2) * b(1)
    end function cross2

    pure logical function owns_edge(edge, jac) result(res)
        real(dp), intent(in) :: edge(2), jac
        real(dp) :: ex, ey
        ex = edge(1) * jac
        ey = edge(2) * jac
        res = (ey > 0.0_dp) .or. (ey == 0.0_dp .and. ex > 0.0_dp)
    end function owns_edge

    pure real(dp) function sum_assumed(a) result(res)
        real(dp), intent(in) :: a(:)
        integer :: i
        res = 0.0_dp
        do i = 1, size(a)
            res = res + a(i)
        end do
    end function sum_assumed

    pure real(dp) function sum_2d_explicit(m) result(res)
        real(dp), intent(in) :: m(2, 2)
        res = m(1, 1) + m(2, 1) + m(1, 2) + m(2, 2)
    end function sum_2d_explicit

    pure integer function count_true(flags) result(res)
        logical, intent(in) :: flags(:)
        integer :: i
        res = 0
        do i = 1, size(flags)
            if (flags(i)) res = res + 1
        end do
    end function count_true

    pure subroutine quad_point(map, xy, uv, depth, hit, half_open)
        type(projected_quad), intent(in) :: map
        real(dp), intent(in) :: xy(2)
        real(dp), intent(out) :: uv(2), depth
        logical, intent(out) :: hit
        logical, intent(in) :: half_open
        real(dp) :: u, v, jac, h(2)
        real(dp), parameter :: tol = 1.0e-12_dp
        integer :: k

        hit = .false.
        uv = 0.0_dp
        depth = 0.0_dp
        u = xy(1)
        v = xy(2)
        h = map%v(:2) + u * map%uv(:2)

        do k = 1, 2
            if (half_open .and. min(u, v, 1.0_dp - u, 1.0_dp - v) <= tol) then
                jac = cross2(map%u(:2) + v * map%uv(:2), h)
                if (u <= tol .and. .not. owns_edge(-h, jac)) cycle
                if (u >= 1.0_dp - tol .and. .not. owns_edge(h, jac)) cycle
                if (v <= tol .and. .not. owns_edge(map%u(:2), jac)) cycle
                if (v >= 1.0_dp - tol .and. .not. owns_edge(-map%u(:2) - map%uv(:2), jac)) cycle
            end if
            hit = .true.
            uv(1) = u
            uv(2) = v
            depth = u + v + sum_assumed(map%u(:2) + v * map%uv(:2))
            exit
        end do
    end subroutine quad_point

end module m_arrays_op_39

program arrays_op_39
    use m_arrays_op_39
    implicit none
    type(projected_quad) :: q
    real(dp) :: uv(2), depth, s
    real(dp) :: mat(3, 3), arr(6), lb(0:4)
    logical :: hit
    integer :: i, j

    q%u = [1.0_dp, 0.5_dp, 9.0_dp]
    q%v = [0.0_dp, 1.0_dp, 8.0_dp]
    q%uv = [0.2_dp, 0.4_dp, 7.0_dp]

    ! Interior point
    call quad_point(q, [0.5_dp, 0.5_dp], uv, depth, hit, .true.)
    if (.not. hit) error stop
    if (abs(uv(1) - 0.5_dp) > 1.0e-12_dp) error stop
    if (abs(uv(2) - 0.5_dp) > 1.0e-12_dp) error stop
    if (abs(depth - (1.0_dp + (1.0_dp + 0.1_dp) + (0.5_dp + 0.2_dp))) > 1.0e-12_dp) error stop

    ! Boundary point exercising owns_edge(-map%u(:2) - map%uv(:2), jac)
    call quad_point(q, [0.5_dp, 1.0_dp], uv, depth, hit, .true.)
    if (hit) error stop

    ! Boundary point exercising owns_edge(map%u(:2), jac)
    call quad_point(q, [0.5_dp, 0.0_dp], uv, depth, hit, .true.)
    if (.not. hit) error stop

    ! 2D fixed-size section expression passed to explicit-shape dummy
    do j = 1, 3
        do i = 1, 3
            mat(i, j) = real(i + 10 * j, dp)
        end do
    end do
    s = sum_2d_explicit(mat(1:2, 2:3) + 2.0_dp * mat(2:3, 1:2))
    if (abs(s - ((21.0_dp + 22.0_dp + 31.0_dp + 32.0_dp) + &
                 2.0_dp * (12.0_dp + 13.0_dp + 22.0_dp + 23.0_dp))) > 1.0e-12_dp) error stop

    ! Strided fixed-size section expression passed to assumed-shape dummy
    arr = [1.0_dp, 2.0_dp, 3.0_dp, 4.0_dp, 5.0_dp, 6.0_dp]
    s = sum_assumed(arr(1:5:2) - arr(2:6:2))
    if (abs(s - (-3.0_dp)) > 1.0e-12_dp) error stop

    ! Elemental intrinsic on fixed-size section expression
    s = sum_assumed(abs(-q%u(:2) - q%uv(:2)))
    if (abs(s - (1.2_dp + 0.9_dp)) > 1.0e-12_dp) error stop

    ! Non-1 lower bound array section expression
    lb = [10.0_dp, 20.0_dp, 30.0_dp, 40.0_dp, 50.0_dp]
    s = sum_assumed(lb(:2) + lb(1:3))
    if (abs(s - (30.0_dp + 50.0_dp + 70.0_dp)) > 1.0e-12_dp) error stop

    ! Logical comparison on fixed-size section expressions
    if (count_true(arr(1:3) + 1.5_dp > arr(2:4)) /= 3) error stop

    ! Empty section expression falls back safely and has size 0
    s = sum_assumed(arr(3:1) + arr(3:1))
    if (abs(s) > 1.0e-12_dp) error stop

    print *, "ok"
end program arrays_op_39
