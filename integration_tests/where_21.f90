! A nonelemental array-valued function is the whole right-hand side of a
! masked WHERE assignment (issue 13685). The whole result is evaluated once;
! only the assignment is masked.
module where_21_mod
    implicit none
    type :: item
        integer :: n
    end type item
contains
    function fi(k) result(r)
        integer, intent(in) :: k
        integer :: r(3)
        r = k
    end function fi

    function mka(k) result(r)
        integer, intent(in) :: k
        type(item) :: r(3)
        integer :: i
        do i = 1, 3
            r(i)%n = k
        end do
    end function mka

    pure function twice(x) result(y)
        real, intent(in) :: x(:)
        real :: y(size(x))
        y = 2*x
    end function twice

    integer function forty()
        forty = 40
    end function forty

    elemental integer function add1(x)
        integer, intent(in) :: x
        add1 = x + 1
    end function add1

    subroutine outer(n, m, a, r)
        integer, intent(in) :: n, m
        real, intent(in) :: a(n, m)
        complex, intent(inout) :: r(n, m)
        where (a /= 0)
            r = inner(a)
        end where
    contains
        pure function inner(x)
            real, intent(in) :: x(:,:)
            complex :: inner(n, m)
            inner = cmplx(x, 1.0)
        end function inner
    end subroutine outer
end module where_21_mod

program where_21
    use where_21_mod
    implicit none
    integer :: v(3), w(3)
    type(item) :: ta(3)
    real :: a(4), b(4), e(2, 3)
    complex :: d(2, 3)
    integer :: i

    v = [1, 2, 3]

    w = 0
    where (v > 1) w = fi(10)
    if (any(w /= [0, 10, 10])) error stop 1

    w = 0
    where (v > 1)
        w = fi(10)
    elsewhere
        w = fi(7)
    end where
    if (any(w /= [7, 10, 10])) error stop 2

    w = 0
    where (v > 1) w = fi(10) + 0
    if (any(w /= [0, 10, 10])) error stop 3

    do i = 1, 3
        ta(i)%n = 0
    end do
    where (v > 1) ta = mka(10)
    if (ta(1)%n /= 0 .or. ta(2)%n /= 10 .or. ta(3)%n /= 10) error stop 4

    a = [1.0, 0.0, 3.0, 0.0]
    b = -1.0
    where (a /= 0) b = twice(a)
    if (any(b /= [2.0, -1.0, 6.0, -1.0])) error stop 5

    e = 4.0
    e(1, 1) = 0.0
    d = (0.0, 0.0)
    call outer(2, 3, e, d)
    if (d(1, 1) /= (0.0, 0.0)) error stop 6
    if (d(2, 3) /= (4.0, 1.0)) error stop 7

    w = 0
    where (v > 1) w = forty()
    if (any(w /= [0, 40, 40])) error stop 8

    w = 0
    where (v > 1) w = add1(v)
    if (any(w /= [0, 3, 4])) error stop 9
end program where_21
