! A nonelemental array function in a WHERE construct is evaluated when its
! statement is reached and not under the mask, including when it is the
! actual argument of another such function or in a nested or ELSEWHERE mask.
module where_23_mod
    implicit none
    integer :: ncalls = 0
    real, target :: store(3)
contains
    function counted(x) result(y)
        real, intent(in) :: x(:)
        real :: y(size(x))
        ncalls = ncalls + 1
        y = 3*x
    end function
    pure function twice(x) result(y)
        real, intent(in) :: x(:)
        real :: y(size(x))
        y = 2*x
    end function
    pure function alloc_twice(x) result(y)
        real, intent(in) :: x(:)
        real, allocatable :: y(:)
        allocate(y(size(x)))
        y = 2*x
    end function
    function ptr_twice(x) result(y)
        real, intent(in) :: x(:)
        real, pointer :: y(:)
        y => store(1:size(x))
        y = 2*x
    end function
    pure function names(x) result(y)
        real, intent(in) :: x(:)
        character(len=3) :: y(size(x))
        integer :: i
        do i = 1, size(x)
            write(y(i), '(i3)') int(x(i))
        end do
    end function
    pure function positive(x) result(y)
        real, intent(in) :: x(:)
        logical :: y(size(x))
        y = x > 0
    end function
    pure function t2(x) result(y)
        real, intent(in) :: x(:,:)
        real :: y(size(x,1), size(x,2))
        y = 2*x
    end function
    ! A nested mask of shape only known at run time, here rank 2
    subroutine nested_big(x, y)
        real, intent(in) :: x(:,:)
        real, intent(inout) :: y(:,:)
        where (x > 0)
            where (big(x))
                y = 1
            elsewhere
                y = 2
            end where
        end where
    end subroutine

    pure function big(x) result(y)
        real, intent(in) :: x(:,:)
        logical :: y(size(x,1), size(x,2))
        y = x > 1
    end function

    elemental real function add1(x)
        real, intent(in) :: x
        add1 = x + 1
    end function
end module where_23_mod

program where_23
    use where_23_mod
    implicit none
    real :: a(3), b(3), c(3), d(2,2), e(2,2)
    integer :: i
    real, allocatable :: f(:,:), g(:,:)
    character(len=3) :: s(3)
    logical :: m(3)

    ! impure call runs exactly once
    m = [.true., .false., .true.]
    a = [1, 2, 3]
    b = 0
    where (m)
        a = 10
        b = counted(a)
    end where
    if (ncalls /= 1) error stop 1
    if (any(b /= [30.0, 0.0, 30.0])) error stop 2

    ! allocatable and pointer results
    a = [1, 2, 3]
    b = 0
    c = 0
    where (m)
        a = 5
        b = alloc_twice(a)
        c = ptr_twice(a) + 1
    end where
    if (any(b /= [10.0, 0.0, 10.0])) error stop 3
    if (any(c /= [11.0, 0.0, 11.0])) error stop 4

    ! character result
    s = 'x'
    a = [1, 2, 3]
    where (m)
        a = 7
        s = names(a)
    end where
    if (s(1) /= '  7' .or. s(2) /= 'x' .or. s(3) /= '  7') error stop 5

    ! masked elsewhere whose mask calls a nonelemental function
    a = [1, -2, -3]
    b = 0
    where (a > 0)
        b = 1
        a = -1
    elsewhere (positive(twice(a)))
        b = 2
    elsewhere
        b = twice(a)
    end where
    if (any(b /= [1.0, -4.0, -6.0])) error stop 6

    ! elemental reference of a nonelemental result
    a = [1, 2, 3]
    b = 0
    where (m)
        a = 0
        b = cos(twice(a))
    end where
    if (any(b /= [1.0, 0.0, 1.0])) error stop 7

    ! inside a loop, rank 2
    do i = 1, 2
        d = i
        e = 0
        where (d > 0)
            d = d + 1
            e = t2(d)
        end where
        if (any(e /= 2*(i + 1))) error stop 8
    end do
    ! the actual of a nonelemental call is itself one
    m = [.true., .true., .true.]
    a = 0
    b = -1
    where (m)
        a = 1
        b = twice(twice(a))
    end where
    if (any(b /= [4.0, 4.0, 4.0])) error stop 9

    ! the same in a nested mask, which sees a = 0 and not a = 1
    a = 1
    c = -1
    where (m)
        a = 0
        where (positive(twice(a)))
            c = 7
        end where
    end where
    if (any(a /= 0) .or. any(c /= -1)) error stop 10
    d = reshape([1., -1., 2., -2.], [2,2])
    e = 0
    call nested_big(d, e)
    if (any(e /= reshape([2., 0., 1., 0.], [2,2]))) error stop 11

    allocate(f(2,3), g(2,3))
    f = reshape([1., -1., 2., -2., 3., -3.], [2,3])
    g = 0
    where (f > 0)
        where (big(f))
            g = 1
        elsewhere
            g = 2
        end where
    end where
    if (any(g /= reshape([2., 0., 1., 0., 1., 0.], [2,3]))) error stop 12
    ! the actual of an elemental function, in an assignment and in a mask
    m = [.true., .false., .true.]
    a = [1, 2, 3]
    b = 0
    where (m)
        a = 0
        b = add1(twice(a))
    end where
    if (any(b /= [1.0, 0.0, 1.0])) error stop 13

    a = [1, 2, 3]
    c = 0
    where (m)
        a = -1
        where (add1(twice(a)) > 0)
            c = 5
        end where
    end where
    if (any(c /= 0)) error stop 14
    print *, "ok"
end program where_23
