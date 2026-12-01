! A nonelemental array function on the right-hand side of a WHERE assignment
! is evaluated when that statement is reached, after earlier assignments in
! the construct, not before the construct and not under the mask.
program where_22
    implicit none
    real :: a(2), b(2), c(2)
    logical :: m(2)

    m = [.true., .true.]
    a = 0
    b = -1
    where (m)
        a = 1
        b = twice(a)
    end where
    if (any(a /= [1.0, 1.0])) error stop 1
    if (any(b /= [2.0, 2.0])) error stop 2

    m = [.true., .false.]
    a = [3.0, 4.0]
    b = -1
    where (m)
        a = 10
    elsewhere
        b = first(a)
    end where
    if (any(a /= [10.0, 4.0])) error stop 3
    if (any(b /= [-1.0, 20.0])) error stop 4

    m = [.true., .false.]
    a = [3.0, 4.0]
    where (m)
        a = first(a)
    end where
    if (any(a /= [6.0, 4.0])) error stop 5

    ! The call is not the whole right-hand side. It still runs after a = 1,
    ! and the mask is not evaluated again after that assignment.
    m = [.true., .true.]
    a = 0
    b = -1
    where (m)
        a = 1
        b = twice(a) + 0
    end where
    if (any(a /= [1.0, 1.0])) error stop 6
    if (any(b /= [2.0, 2.0])) error stop 7

    a = 0
    b = -1
    where (a == 0)
        a = 1
        b = twice(a) + 0
    end where
    if (any(a /= [1.0, 1.0])) error stop 8
    if (any(b /= [2.0, 2.0])) error stop 9

    ! A nested mask sees assignments already executed, not later ones.
    ! positive is not elemental, so it must not run before a = 0.
    m = [.true., .true.]
    a = 1
    b = -1
    c = -1
    where (m)
        a = 0
        where (positive(a))
            b = 5
        end where
        a = 2
        where (positive(a))
            c = 7
        end where
    end where
    if (any(a /= [2.0, 2.0])) error stop 10
    if (any(b /= [-1.0, -1.0])) error stop 11
    if (any(c /= [7.0, 7.0])) error stop 12
contains
    pure function twice(x) result(y)
        real, intent(in) :: x(:)
        real :: y(size(x))
        y = 2*x
    end function twice

    pure function first(x) result(y)
        real, intent(in) :: x(:)
        real :: y(size(x))
        y = 2*x(1)
    end function first

    pure function positive(x) result(y)
        real, intent(in) :: x(:)
        logical :: y(size(x))
        y = x > 0
    end function positive
end program where_22
