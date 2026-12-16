program array_section_45
    implicit none
    real :: a(3), b(6), v(5), w(4)
    real :: mat(4, 4), mat2(4, 4), x(4), alpha
    real :: lb(-2:3), empty_arr(5:3)
    real(8) :: d8(4)
    integer :: iv(6), jv(4), ncalls, i, j, k, n
    integer(8) :: i8(4)
    complex :: z(4), z2(4)

    ! 1. Section RHS assigned to whole array (issue #16290 h1)
    b = 0.0
    do i = 1, 6
        b(i) = i
    end do
    a = b(2:4)
    if (a(1) /= 2.0 .or. a(2) /= 3.0 .or. a(3) /= 4.0) error stop 1

    ! 2. Section LHS assigned from section RHS (issue #16290 g2)
    v = 0.0
    v(1:3) = b(4:6)
    if (v(1) /= 4.0 .or. v(2) /= 5.0 .or. v(3) /= 6.0) error stop 2
    if (v(4) /= 0.0 .or. v(5) /= 0.0) error stop 3

    ! 3. 2D rank-reduced section with runtime bounds and broadcast (issue #16290 s1)
    mat = 1.0
    x = 2.0
    alpha = 0.5
    n = 4
    do j = 1, n
        mat(j:n, j) = mat(j:n, j) + alpha * x(j:n) * x(j)
    end do
    do j = 1, n
        do i = 1, n
            if (i >= j) then
                if (mat(i, j) /= 3.0) error stop 4
            else
                if (mat(i, j) /= 1.0) error stop 5
            end if
        end do
    end do

    ! 4. Strided positive and negative sections
    v = 0.0
    v(1:5:2) = b(6:1:-2)
    if (v(1) /= 6.0 .or. v(2) /= 0.0 .or. v(3) /= 4.0 .or. v(4) /= 0.0 .or. v(5) /= 2.0) error stop 6
    w = 0.0
    w(4:1:-1) = b(1:4)
    if (w(1) /= 4.0 .or. w(2) /= 3.0 .or. w(3) /= 2.0 .or. w(4) /= 1.0) error stop 7

    ! 5. Omitted bounds
    w = 0.0
    w(:) = b(:4)
    if (w(1) /= 1.0 .or. w(2) /= 2.0 .or. w(3) /= 3.0 .or. w(4) /= 4.0) error stop 8
    w(2:) = b(4:)
    if (w(1) /= 1.0 .or. w(2) /= 4.0 .or. w(3) /= 5.0 .or. w(4) /= 6.0) error stop 9

    ! 6. Empty sections (must not modify target)
    w = 7.0
    w(4:2) = b(5:3)
    w(1:3:-1) = 99.0
    w(4:2) = 99.0
    if (w(1) /= 7.0 .or. w(2) /= 7.0 .or. w(3) /= 7.0 .or. w(4) /= 7.0) error stop 10

    ! 7. Non-1 lower bounds
    lb = 0.0
    lb(-1:2) = b(2:5)
    if (lb(-2) /= 0.0 .or. lb(-1) /= 2.0 .or. lb(0) /= 3.0) error stop 11
    if (lb(1) /= 4.0 .or. lb(2) /= 5.0 .or. lb(3) /= 0.0) error stop 12
    lb(:) = lb(:) + 1.0
    if (lb(-2) /= 1.0 .or. lb(-1) /= 3.0 .or. lb(3) /= 1.0) error stop 13

    ! 8. Self-overlap / aliasing (1D forward, backward, reverse, expression, whole=rev)
    do i = 1, 5
        v(i) = i * 10
    end do
    v(2:5) = v(1:4)
    if (v(1) /= 10.0 .or. v(2) /= 10.0 .or. v(3) /= 20.0 .or. v(4) /= 30.0 .or. v(5) /= 40.0) error stop 14

    do i = 1, 5
        v(i) = i * 10
    end do
    v(1:4) = v(2:5)
    if (v(1) /= 20.0 .or. v(2) /= 30.0 .or. v(3) /= 40.0 .or. v(4) /= 50.0 .or. v(5) /= 50.0) error stop 15

    do i = 1, 4
        w(i) = i
    end do
    w(1:4) = w(4:1:-1)
    if (w(1) /= 4.0 .or. w(2) /= 3.0 .or. w(3) /= 2.0 .or. w(4) /= 1.0) error stop 16

    w = w(4:1:-1)
    if (w(1) /= 1.0 .or. w(2) /= 2.0 .or. w(3) /= 3.0 .or. w(4) /= 4.0) error stop 17

    do i = 1, 5
        v(i) = i
    end do
    v(1:3) = v(1:3) + v(2:4)
    if (v(1) /= 3.0 .or. v(2) /= 5.0 .or. v(3) /= 7.0 .or. v(4) /= 4.0 .or. v(5) /= 5.0) error stop 18

    ! 9. 2D sections, scalar broadcast to 2D section, 2D overlap, and cross-slice overlap
    do j = 1, 4
        do i = 1, 4
            mat(i, j) = i + 10 * j
        end do
    end do
    mat2 = 0.0
    mat2(1:2, 2:4) = mat(2:3, 1:3)
    if (mat2(1, 2) /= 12.0 .or. mat2(2, 2) /= 13.0 .or. mat2(1, 3) /= 22.0 .or. mat2(2, 4) /= 33.0) error stop 19
    mat2(1:2, 2:3) = -5.0
    if (mat2(1, 2) /= -5.0 .or. mat2(2, 3) /= -5.0 .or. mat2(2, 4) /= 33.0) error stop 20

    mat(1:3, 2:4) = mat(2:4, 1:3)
    if (mat(1, 2) /= 12.0 .or. mat(3, 2) /= 14.0 .or. mat(1, 3) /= 22.0 .or. mat(3, 4) /= 34.0) error stop 21

    do j = 1, 4
        do i = 1, 4
            mat(i, j) = i + 10 * j
        end do
    end do
    mat(2, 1:3) = mat(1:3, 2)
    if (mat(2, 1) /= 21.0 .or. mat(2, 2) /= 22.0 .or. mat(2, 3) /= 23.0) error stop 22

    ! 10. Numeric types, casts, and unary minus
    do i = 1, 6
        iv(i) = i
    end do
    jv = 0
    jv(1:3) = -iv(2:4)
    if (jv(1) /= -2 .or. jv(2) /= -3 .or. jv(3) /= -4 .or. jv(4) /= 0) error stop 23
    a = iv(2:4)
    if (a(1) /= 2.0 .or. a(2) /= 3.0 .or. a(3) /= 4.0) error stop 24
    d8 = 0.0d0
    d8(2:4) = iv(1:3) + 0.5d0
    if (d8(1) /= 0.0d0 .or. d8(2) /= 1.5d0 .or. d8(3) /= 2.5d0 .or. d8(4) /= 3.5d0) error stop 25
    i8 = 0_8
    i8(1:3) = iv(4:6) * 10_8
    if (i8(1) /= 40_8 .or. i8(2) /= 50_8 .or. i8(3) /= 60_8 .or. i8(4) /= 0_8) error stop 26
    z(1) = (1.0, -1.0)
    z(2) = (2.0, -2.0)
    z(3) = (3.0, -3.0)
    z(4) = (4.0, -4.0)
    z2 = (0.0, 0.0)
    z2(2:4) = z(1:3) + (1.0, 2.0)
    if (z2(2) /= (2.0, 1.0)) error stop 27
    if (z2(4) /= (4.0, -1.0)) error stop 28

    ! 11. Section bounds with side effects evaluated once
    ncalls = 0
    a = b(next_idx(2):next_idx(4))
    if (ncalls /= 2) error stop 29
    if (a(1) /= 2.0 .or. a(2) /= 3.0 .or. a(3) /= 4.0) error stop 30

    ! 12. Standalone sections: print, intent(in/out/inout), assumed-shape & dynamic explicit-shape
    print *, b(1:6:2)
    print *, mat(1:2, 2:3)
    call check_1d(b(2:4), 2.0, 3.0, 4.0)
    call check_1d(b(2:4) + 1.0, 3.0, 4.0, 5.0)
    call check_2d(mat(1:2, 3:4), mat(1, 3), mat(2, 4))

    v = 0.0
    call fill_out(v(2:4), 8.0)
    if (v(1) /= 0.0 .or. v(2) /= 8.0 .or. v(3) /= 8.0 .or. v(4) /= 8.0 .or. v(5) /= 0.0) error stop 31
    call scale_inout(v(1:5:2), 2.0)
    if (v(1) /= 0.0 .or. v(2) /= 8.0 .or. v(3) /= 16.0 .or. v(4) /= 8.0 .or. v(5) /= 0.0) error stop 32

    do i = 1, 5
        v(i) = i
    end do
    call shift_assumed(v)
    if (v(1) /= 1.0 .or. v(2) /= 1.0 .or. v(3) /= 2.0 .or. v(4) /= 3.0 .or. v(5) /= 4.0) error stop 33
    call copy_explicit(5, v)
    if (v(1) /= 1.0 .or. v(2) /= 1.0 .or. v(3) /= 1.0 .or. v(4) /= 2.0 .or. v(5) /= 3.0) error stop 34

    ! 13. lbound/ubound on zero-sized array, non-1 lower bound, and do while
    if (lbound(empty_arr, 1) /= 1) error stop 37
    if (ubound(empty_arr, 1) /= 0) error stop 38
    if (lbound(lb, 1) /= -2 .or. ubound(lb, 1) /= 3) error stop 39

    i = 1
    k = 0
    do while (i <= ubound(b, 1))
        k = k + 1
        i = i + 1
    end do
    if (k /= 6) error stop 40

contains

    integer function next_idx(k)
        integer, intent(in) :: k
        ncalls = ncalls + 1
        next_idx = k
    end function

    subroutine check_1d(arr, e1, e2, e3)
        real, intent(in) :: arr(:)
        real, intent(in) :: e1, e2, e3
        if (arr(1) /= e1 .or. arr(2) /= e2 .or. arr(3) /= e3) error stop 35
    end subroutine

    subroutine check_2d(arr, e11, e22)
        real, intent(in) :: arr(:,:)
        real, intent(in) :: e11, e22
        if (arr(1, 1) /= e11 .or. arr(2, 2) /= e22) error stop 36
    end subroutine

    subroutine fill_out(arr, val)
        real, intent(out) :: arr(:)
        real, intent(in) :: val
        arr = val
    end subroutine

    subroutine scale_inout(arr, factor)
        real, intent(inout) :: arr(:)
        real, intent(in) :: factor
        arr(:) = arr(:) * factor
    end subroutine

    subroutine shift_assumed(arr)
        real, intent(inout) :: arr(:)
        arr(2:) = arr(:4)
    end subroutine

    subroutine copy_explicit(m, arr)
        integer, intent(in) :: m
        real, intent(inout) :: arr(m)
        arr(2:m) = arr(1:m-1)
    end subroutine

end program
