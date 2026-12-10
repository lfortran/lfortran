! Valid element accesses of assumed-size dummy arrays: the default run-time
! bounds check covers every dimension except the upper bound of the last.
module assumed_size_bounds_check_01_m
    use iso_c_binding, only: c_int
    implicit none
    type :: t
        integer :: v
    end type
contains
    real function sum2(x, n, m)
        integer, intent(in) :: n, m
        real, intent(in) :: x(n, *)
        integer :: i, j
        sum2 = 0
        do j = 1, m
            do i = 1, n
                sum2 = sum2 + x(i, j)
            end do
        end do
    end function

    real function sum1(x, lo, hi)
        integer, intent(in) :: lo, hi
        real, intent(in) :: x(0:*)
        integer :: i
        sum1 = 0
        do i = lo, hi
            sum1 = sum1 + x(i)
        end do
    end function

    subroutine set3(x, k)
        integer, intent(in) :: k
        integer, intent(inout) :: x(2, -1:1, 2:*)
        x(2, 1, k) = 100 * k
    end subroutine

    integer function last(c, n)
        integer, intent(in) :: n
        character(len=1), intent(in) :: c(*)
        last = iachar(c(n))
    end function

    integer function vsum(x, n)
        integer, intent(in) :: n
        class(t), intent(in) :: x(*)
        integer :: i
        vsum = 0
        do i = 1, n
            vsum = vsum + x(i)%v
        end do
    end function

    integer function nth(c, n)
        integer, intent(in) :: n
        character(len=*), intent(in) :: c(*)
        nth = iachar(c(n)(2:2))
    end function

    integer(c_int) function cget(x, i, j) bind(c)
        integer(c_int), intent(in) :: x(2, *)
        integer(c_int), value :: i, j
        cget = x(i, j)
    end function

    real function first(y)
        real, intent(in) :: y(*)
        first = y(1)
    end function

    real function from(x, i)
        real, intent(in) :: x(*)
        integer, intent(in) :: i
        ! Sequence association: x(i) starts the array y of first.
        from = first(x(i))
    end function
end module

program assumed_size_bounds_check_01
    use iso_c_binding, only: c_int
    use assumed_size_bounds_check_01_m
    implicit none
    real :: a(3, 4), b(10)
    integer :: c(2, 3, 5)
    integer(c_int) :: ca(2, 3, 5)
    character(len=1) :: s(4) = ['a', 'b', 'c', 'd']
    character(len=2) :: cs(3) = ['ab', 'cd', 'ef']
    type(t) :: tv(3)
    integer :: i
    a = reshape([(real(i), i = 1, 12)], [3, 4])
    b = [(real(i), i = 1, 10)]
    c = 0
    ! The last extent of x in sum2 is not known; j runs to 4.
    if (abs(sum2(a, 3, 4) - 78) > 1e-5) error stop
    ! Assumed-size of a section: x(0:*) is associated with b(3:10).
    if (abs(sum1(b(3:), 0, 7) - 52) > 1e-5) error stop
    if (abs(sum1(b, 9, 9) - 10) > 1e-5) error stop
    call set3(c, 6)
    if (c(2, 3, 5) /= 600) error stop
    if (sum(c) /= 600) error stop
    if (last(s, 4) /= iachar('d')) error stop
    if (abs(from(b, 7) - 7) > 1e-5) error stop
    tv%v = [1, 2, 3]
    if (vsum(tv, 3) /= 6) error stop
    if (nth(cs, 3) /= iachar('f')) error stop
    ca = 0_c_int
    ca(2, 3, 5) = 7_c_int
    if (cget(ca, 2_c_int, 15_c_int) /= 7_c_int) error stop
    print *, "ok"
end program
