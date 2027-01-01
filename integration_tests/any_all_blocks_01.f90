program any_all_blocks_01
    ! ANY and ALL of a comparison of array elements, for sizes below, at and
    ! above multiples of the number of elements that are tested together
    implicit none
    type :: t
        integer, allocatable :: index(:)
        real(8), allocatable :: v(:, :)
    end type
    type(t) :: a
    integer :: n, k

    do n = 0, 100
        allocate(a%index(-3:n - 4), a%v(n, 3))
        a%index = 1
        a%v = 1.0d0
        if (any_equal(a, 2)) error stop 1
        if (.not. all_equal(a%index, 1)) error stop 2
        if (any(a%v < 0)) error stop 3
        if (any_pair(a%index, a%index)) error stop 4
        do k = 1, n
            a%index(k - 4) = 2
            a%v(k, 1 + modulo(k, 3)) = -1.0d0
            if (.not. any_equal(a, 2)) error stop 5
            if (all_equal(a%index, 1)) error stop 6
            if (.not. any(a%v < 0)) error stop 7
            if (.not. any(a%v(:, 1 + modulo(k, 3)) < 0)) error stop 8
            if (any(a%v(:k-1, 1 + modulo(k, 3)) < 0)) error stop 9
            if (any(a%v(k+1:, 1 + modulo(k, 3)) < 0)) error stop 10
            if (.not. any_pair(a%index, a%index)) error stop 11
            if (any_pair(a%index(::2), a%index(::2)) .neqv. modulo(k, 2) == 1) error stop 12
            if (all(a%index(n-4:-3:-1) == 1 .and. a%index(:) == 1)) error stop 13
            a%index(k - 4) = 1
            a%v(k, 1 + modulo(k, 3)) = 1.0d0
        end do
        deallocate(a%index, a%v)
    end do
    do n = 1, 100
        call limits(n)
    end do
    print *, "ok"

contains

    logical function any_equal(this, f)
        class(t), intent(in) :: this
        integer, intent(in) :: f
        any_equal = any(this%index == f)
    end function

    logical function all_equal(x, f)
        integer, intent(in) :: x(:), f
        all_equal = all(x == f)
    end function

    logical function any_pair(x, y)
        integer, intent(in) :: x(0:), y(5:)
        any_pair = any(x > 1 .and. .not. y == 1)
    end function

    ! Bounds at the limits of the default integers
    subroutine limits(n)
        integer, intent(in) :: n
        integer, parameter :: h = huge(1)
        integer, allocatable :: low(:), high(:)
        allocate(low(-h:-h+n-1), high(h-n:h-1))
        low = 1
        high = 1
        if (any(low == 2) .or. any(high == 2)) error stop 14
        if (.not. all(low == 1) .or. .not. all(high == 1)) error stop 15
        low(-h+n-1) = 2
        high(h-1) = 2
        if (.not. any(low == 2) .or. .not. any(high == 2)) error stop 16
        if (all(low == 1) .or. all(high == 1)) error stop 17
    end subroutine

end program
