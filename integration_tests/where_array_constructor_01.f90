program where_array_constructor_01
    ! Array constructors with an implied DO in the statements of a WHERE
    ! construct whose target is a pointer or a target
    implicit none
    integer, pointer :: p(:)
    integer, target :: t(5)
    integer :: b(5), bit(3), i, j
    logical :: mask(5)

    bit = [1, 2, 4]
    mask = [.true., .false., .true., .true., .false.]
    allocate(p(5))

    p = 0
    do i = 1, 3
        where (mask) p = ibset(p, [(bit(i), j=1, size(p))])
    end do
    if (any(p /= [22, 0, 22, 22, 0])) error stop 1

    ! The constructor reads what the statement before it assigns
    p = 1
    b = [1, 2, 3, 4, 5]
    where (mask)
        b = b + 10
        p = p + [(b(j), j=1, size(p))]
    elsewhere
        p = p - [(j, j=1, size(p))]
        b = p
    end where
    if (any(b /= [11, -1, 13, 14, -4])) error stop 2
    if (any(p /= [12, -1, 14, 15, -4])) error stop 3

    ! Nested constructs
    p = [5, 4, 3, 2, 1]
    where (mask)
        where (p > [(j, j=1, size(p))])
            p = p*[(j + 1, j=1, size(p))]
        elsewhere
            p = -p + [(10*j, j=1, size(p))]
        end where
    end where
    if (any(p /= [10, 4, 27, 38, 1])) error stop 4

    ! A mask without true elements
    p = 7
    t = 3
    where (p < 0)
        p = p + [(j, j=1, size(p))]
        t = p + reversed([(j, j=1, size(p))])
    elsewhere
        t = t + reversed([(p(j), j=1, size(p))])
    end where
    if (any(p /= 7) .or. any(t /= 10)) error stop 5

    deallocate(p)
    p => t(5:1:-1)
    t = [1, 2, 3, 4, 5]
    where (t > 2) p = t + [(100*j, j=1, size(t))]
    if (any(t /= [505, 404, 303, 4, 5])) error stop 6

contains

    pure function reversed(x) result(r)
        integer, intent(in) :: x(:)
        integer :: r(size(x))
        r = x(size(x):1:-1)
    end function

end program
