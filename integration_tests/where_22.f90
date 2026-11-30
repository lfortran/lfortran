! A nonelemental array function on the right-hand side of a WHERE assignment
! is evaluated when that statement is reached, after earlier assignments in
! the construct, not before the construct and not under the mask.
program where_22
    implicit none
    real :: a(2), b(2)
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
end program where_22
