module derived_types_vector_subscript_05_m
    implicit none
    type :: u
        integer :: v(2)
    end type
    type :: t
        integer :: c(3)
        type(u) :: b
    end type
    type, extends(t) :: t2
        integer :: extra
    end type
contains
    subroutine set_const(a, ids)
        class(t), intent(inout) :: a(:)
        integer, intent(in) :: ids(:)
        a(ids)%c(1) = 5
    end subroutine

    subroutine set_expr(a, ids)
        class(t), intent(inout) :: a(:)
        integer, intent(in) :: ids(:)
        a(ids)%c(1) = a(ids)%c(2) + 1
    end subroutine

    subroutine set_array(a, ids)
        class(t), intent(inout) :: a(:)
        integer, intent(in) :: ids(:)
        a(ids)%c(3) = [8, 9]
    end subroutine

    subroutine set_nested(a, ids)
        class(t), intent(inout) :: a(:)
        integer, intent(in) :: ids(:)
        a(ids)%b%v(2) = 7
    end subroutine

    subroutine set_rank2(g)
        class(t), intent(inout) :: g(:, :)
        g([3, 1], 1:2)%c(2) = 0
    end subroutine

    subroutine get(a, ids, r, s)
        class(t), intent(in) :: a(:)
        integer, intent(in) :: ids(:)
        integer, intent(out) :: r(:), s(:)
        r = a(ids)%c(2)
        s = a(ids)%b%v(1)
    end subroutine
end module

program derived_types_vector_subscript_05
    use derived_types_vector_subscript_05_m
    implicit none
    type(t) :: a(4), g(3, 2)
    type(t2) :: e(4)
    integer :: i, j, r(2), s(2)

    do i = 1, 4
        a(i)%c = [i, 10*i, 100*i]
        a(i)%b%v = [-i, -10*i]
        e(i)%c = [i, 10*i, 100*i]
        e(i)%b%v = [-i, -10*i]
        e(i)%extra = 1000*i
    end do
    do j = 1, 2
        do i = 1, 3
            g(i, j)%c = 10*i + j
        end do
    end do

    call set_const(a, [4, 2])
    if (any(a%c(1) /= [1, 5, 3, 5])) error stop 1

    call set_expr(a, [3, 1])
    if (any(a%c(1) /= [11, 5, 31, 5])) error stop 2

    call set_array(a, [4, 2])
    if (any(a%c(3) /= [100, 9, 300, 8])) error stop 3

    call set_nested(a, [2, 3])
    if (any(a%b%v(2) /= [-10, 7, 7, -40])) error stop 4
    if (any(a%b%v(1) /= [-1, -2, -3, -4])) error stop 5

    call get(a, [4, 1], r, s)
    if (any(r /= [40, 10])) error stop 6
    if (any(s /= [-4, -1])) error stop 7

    call set_rank2(g)
    if (any(g(:, 1)%c(2) /= [0, 21, 0])) error stop 8
    if (any(g(:, 2)%c(2) /= [0, 22, 0])) error stop 9
    if (any(g(:, 1)%c(1) /= [11, 21, 31])) error stop 10

    call set_const(e, [1, 3])
    if (any(e%c(1) /= [5, 2, 5, 4])) error stop 11
    call set_nested(e, [4])
    if (any(e%b%v(2) /= [-10, -20, -30, 7])) error stop 12
    if (any(e%extra /= [1000, 2000, 3000, 4000])) error stop 13
    call get(e, [3, 2], r, s)
    if (any(r /= [30, 20])) error stop 14
    if (any(s /= [-3, -2])) error stop 15

    print *, "ok"
end program
