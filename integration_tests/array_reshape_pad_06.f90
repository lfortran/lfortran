program array_reshape_pad_06
    ! `pad` with a `source` that is not stored inline (allocatable, array
    ! section, explicit-shape dummy with run-time bounds) or whose elements
    ! are of a derived type with an allocatable component, of which every
    ! element of the result owns a copy
    implicit none
    type :: t
        integer, allocatable :: a(:)
    end type
    type(t) :: v(6), v4(4), p(2)
    type(t), allocatable :: q(:,:)
    integer, allocatable :: s(:), r(:,:)
    integer :: ip(2), i, j, iter

    do i = 1, 6
        allocate(v(i)%a(2))
        v(i)%a = i
    end do
    do i = 1, 4
        allocate(v4(i)%a(1))
        v4(i)%a = 10*i
    end do
    allocate(p(1)%a(2), p(2)%a(1))
    p(1)%a = -1
    p(2)%a = -2

    ! Derived-type section `source`
    do iter = 1, 3
        allocate(q(3,2))
        q = reshape(v(1:4), [3, 2], pad=p)
        do j = 1, 2
            do i = 1, 3
                if (i + 3*(j-1) <= 4) then
                    if (any(q(i,j)%a /= [i + 3*(j-1), i + 3*(j-1)])) error stop
                end if
            end do
        end do
        if (any(q(2,2)%a /= [-1, -1])) error stop
        if (any(q(3,2)%a /= [-2])) error stop
        q(1,1)%a(1) = 100
        q(2,2)%a(1) = 100
        q(3,2)%a(1) = 100
        if (v(1)%a(1) /= 1) error stop
        if (p(1)%a(1) /= -1) error stop
        if (p(2)%a(1) /= -2) error stop
        deallocate(q)
    end do
    if (any(v(1)%a /= [1, 1])) error stop
    if (any(p(1)%a /= [-1, -1])) error stop

    ! Fixed-size derived-type `source`, `pad` repeated
    allocate(q(3,3))
    q = reshape(v4, [3, 3], pad=p)
    if (any(q(1,1)%a /= [10])) error stop
    if (any(q(1,2)%a /= [40])) error stop
    if (any(q(2,2)%a /= [-1, -1])) error stop
    if (any(q(3,2)%a /= [-2])) error stop
    if (any(q(1,3)%a /= [-1, -1])) error stop
    if (any(q(2,3)%a /= [-2])) error stop
    if (any(q(3,3)%a /= [-1, -1])) error stop
    q(2,2)%a(1) = 7
    if (q(1,3)%a(1) /= -1) error stop
    if (p(1)%a(1) /= -1) error stop
    deallocate(q)

    ! Allocatable integer `source`, with and without `order`
    ip = [-1, -2]
    allocate(s(4))
    s = [1, 2, 3, 4]
    allocate(r(3,3))
    r = reshape(s, [3, 3], pad=ip)
    if (any(reshape(r, [9]) /= [1, 2, 3, 4, -1, -2, -1, -2, -1])) error stop
    r = reshape(s(1:3), [3, 3], pad=ip, order=[2, 1])
    if (any(reshape(r, [9]) /= [1, -1, -2, 2, -2, -1, 3, -1, -2])) error stop
    call check_explicit_shape(s, 3)

    print *, "ok"

contains

    subroutine check_explicit_shape(x, n)
        integer, intent(in) :: n
        integer, intent(in) :: x(n)
        integer :: rr(2,3)
        rr = reshape(x, [2, 3], pad=[-1, -2])
        if (any(reshape(rr, [6]) /= [1, 2, 3, -1, -2, -1])) error stop
    end subroutine

end program
