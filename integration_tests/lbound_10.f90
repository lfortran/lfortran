module lbound_10_mod
    implicit none
contains
    subroutine mod_copy_2d(tabout, tabin, l, m, inf1, sup1, inf2, sup2)
        integer, dimension(2), intent(in) :: l, m, inf1, sup1, inf2, sup2
        real, dimension(l(1):, l(2):), intent(out) :: tabout
        real, dimension(m(1):, m(2):), intent(in) :: tabin
        tabout(inf1(1):sup1(1), inf1(2):sup1(2)) = &
            tabin(inf2(1):sup2(1), inf2(2):sup2(2))
    end subroutine

    subroutine mod_copy_4d(tabout, tabin, l, m)
        integer, dimension(4), intent(in) :: l, m
        real, dimension(l(1):, l(2):, l(3):, l(4):), intent(out) :: tabout
        real, dimension(m(1):, m(2):, m(3):, m(4):), intent(in) :: tabin
        tabout = tabin
    end subroutine

    subroutine mod_alloc_it(lb, ub, sh, nbdim, res)
        integer, intent(in) :: nbdim
        integer, dimension(nbdim), intent(in) :: lb, ub, sh
        integer, intent(out) :: res(3 * nbdim)
        res(1:nbdim) = lb
        res(nbdim+1:2*nbdim) = ub
        res(2*nbdim+1:3*nbdim) = sh
    end subroutine

    integer function mod_sum_bounds(a, lb, ub) result(s)
        integer, dimension(2), intent(in) :: lb, ub
        real, dimension(lb(1):, lb(2):), intent(in) :: a
        s = sum(lb) + sum(ub) + int(a(lb(1), lb(2))) + int(a(ub(1), ub(2)))
    end function

    integer function mod_sum_explicit(v, n) result(s)
        integer, intent(in) :: n
        integer, dimension(n), intent(in) :: v
        s = sum(v)
    end function
end module

program lbound_10
    use lbound_10_mod
    implicit none
    real, pointer :: a(:,:), b(:,:)
    real :: f(2, 3)
    real, allocatable :: c2(:,:), d2(:,:)
    real, allocatable :: c3(:,:,:), d3(:,:,:)
    real, allocatable :: c4(:,:,:,:), d4(:,:,:,:)
    integer :: inf1(2), sup1(2), inf2(2), sup2(2)
    integer :: res(6), n, i, k, s

    ! Pointer arrays with non-1 lower bounds passed to internal and module
    ! subroutines with assumed-shape dummies (pass_array_by_data)
    allocate(a(-1:2, 0:3))
    allocate(b(5:8, -2:1))
    a = 0.0
    b = 42.0
    b(6, -1) = 7.0
    inf1 = [0, 1]; sup1 = [1, 2]
    inf2 = [6, -1]; sup2 = [7, 0]

    call internal_copy_2d(a, b, lbound(a), lbound(b), inf1, sup1, inf2, sup2)
    if (abs(a(0, 1) - 7.0) > 1e-6) error stop 1
    if (abs(a(1, 2) - 42.0) > 1e-6) error stop 2

    a = 0.0
    call mod_copy_2d(a, b, lbound(a), lbound(b), inf1, sup1, inf2, sup2)
    if (abs(a(0, 1) - 7.0) > 1e-6) error stop 3
    if (abs(a(1, 2) - 42.0) > 1e-6) error stop 4

    ! Allocatable arrays (triggers pass_array_by_data specialization)
    allocate(c2(-1:2, 0:3), d2(5:8, -2:1))
    c2 = 0.0
    d2 = 11.0
    d2(6, -1) = 19.0
    call internal_copy_2d(c2, d2, lbound(c2), lbound(d2), inf1, sup1, inf2, sup2)
    if (abs(c2(0, 1) - 19.0) > 1e-6) error stop 5
    if (abs(c2(1, 2) - 11.0) > 1e-6) error stop 6

    ! Rank 3 and rank 4 allocatables with non-1 lower bounds
    allocate(c3(-2:0, 1:2, 3:5), d3(0:2, -1:0, 1:3))
    c3 = 0.0
    d3 = 9.0
    d3(0, -1, 1) = 13.0
    call internal_copy_3d(c3, d3, lbound(c3), lbound(d3))
    if (abs(c3(-2, 1, 3) - 13.0) > 1e-6) error stop 7
    if (abs(c3(0, 2, 5) - 9.0) > 1e-6) error stop 8

    allocate(c4(-1:0, 2:3, 0:1, -2:-1), d4(1:2, 1:2, 1:2, 1:2))
    c4 = 0.0
    d4 = 5.0
    d4(2, 2, 2, 2) = 17.0
    call mod_copy_4d(c4, d4, lbound(c4), lbound(d4))
    if (abs(c4(-1, 2, 0, -2) - 5.0) > 1e-6) error stop 9
    if (abs(c4(0, 3, 1, -1) - 17.0) > 1e-6) error stop 10

    ! Non-constant explicit-shape PointerArray dummy (no pass_array_by_data)
    n = 2
    call mod_alloc_it(lbound(a), ubound(a), shape(a), n, res)
    if (any(res /= [-1, 0, 2, 3, 4, 4])) error stop 11

    ! Constant-bounds explicit-shape array
    call check_const(ubound(f), [2, 3])
    call check_const(lbound(f), [1, 1])
    call check_const(shape(f), [2, 3])

    ! Non-default kind=8 lbound/ubound/shape
    call check_kind8(lbound(a, kind=8), [-1_8, 0_8])
    call check_kind8(ubound(a, kind=8), [2_8, 3_8])
    call check_kind8(shape(a, kind=8), [4_8, 4_8])

    ! Parenthesized expressions and array sections
    call check_const(lbound((a)), [1, 1])
    call check_const(ubound((a)), [4, 4])
    call check_const(lbound(a(0:1, 1:2)), [1, 1])
    call check_const(ubound(a(0:1, 1:2)), [2, 2])
    call check_const(shape(a(0:1, 1:2)), [2, 2])

    ! Inline array constructors and assumed-size dummies
    k = 10
    call check_const([1, 2], [1, 2])
    call check_const([k, k + 1], [10, 11])
    call check_const([(i, i = 1, 2)], [1, 2])
    call check_assumed_size(lbound(a), n, [-1, 0])
    call check_assumed_size(ubound(a), n, [2, 3])
    call check_assumed_size([k, k + 2], n, [10, 12])

    ! FunctionCall with pass_array_by_data and direct PointerArray dummy
    a(-1, 0) = 3.0
    a(2, 3) = 5.0
    s = mod_sum_bounds(a, lbound(a), ubound(a))
    if (s /= (-1 + 0 + 2 + 3 + 3 + 5)) error stop 12

    c2(-1, 0) = 4.0
    c2(2, 3) = 6.0
    s = mod_sum_bounds(c2, lbound(c2), ubound(c2))
    if (s /= (-1 + 0 + 2 + 3 + 4 + 6)) error stop 13

    s = mod_sum_explicit(lbound(a), n) + mod_sum_explicit(ubound(a), n) + &
        mod_sum_explicit(shape(a), n) + mod_sum_explicit([k, k + 1], n)
    if (s /= (-1 + 2 + 3 + 8 + 21)) error stop 14

    deallocate(a, b, c2, d2, c3, d3, c4, d4)
    print *, "ok"
contains
    subroutine internal_copy_2d(tabout, tabin, l, m, inf1, sup1, inf2, sup2)
        integer, dimension(2), intent(in) :: l, m, inf1, sup1, inf2, sup2
        real, dimension(l(1):, l(2):), intent(out) :: tabout
        real, dimension(m(1):, m(2):), intent(in) :: tabin
        tabout(inf1(1):sup1(1), inf1(2):sup1(2)) = &
            tabin(inf2(1):sup2(1), inf2(2):sup2(2))
    end subroutine

    subroutine internal_copy_3d(tabout, tabin, l, m)
        integer, dimension(3), intent(in) :: l, m
        real, dimension(l(1):, l(2):, l(3):), intent(out) :: tabout
        real, dimension(m(1):, m(2):, m(3):), intent(in) :: tabin
        tabout = tabin
    end subroutine

    subroutine check_const(u, expected)
        integer, intent(in) :: u(2), expected(2)
        if (any(u /= expected)) error stop 15
    end subroutine

    subroutine check_kind8(u, expected)
        integer(8), intent(in) :: u(2), expected(2)
        if (any(u /= expected)) error stop 16
    end subroutine

    subroutine check_assumed_size(u, m, expected)
        integer, intent(in) :: m
        integer, intent(in) :: u(*), expected(m)
        if (any(u(1:m) /= expected)) error stop 17
    end subroutine
end program
