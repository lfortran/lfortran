program arrays_reshape_70
    ! reshape with order= given by an optional dummy argument: an absent
    ! one means no order= (#14262). GFortran reads an absent order= as
    ! zeros, so this test is not run with it.
    implicit none
    type :: arrays_reshape_70_t
        integer, allocatable :: a(:)
    end type arrays_reshape_70_t
    integer :: i
    type(arrays_reshape_70_t), allocatable :: tv(:)

    call check_constant([1, 2, 3, 4])
    call check_constant([1, 3, 2, 4], [2, 1])
    call check_variable([1, 2, 3, 4])
    call check_variable([1, 3, 2, 4], [2, 1])
    call check_explicit([1, 2, 3, 4])
    call check_explicit([1, 3, 2, 4], [2, 1])
    call check_associate([1, 2, 3, 4])
    call check_associate([1, 3, 2, 4], [2, 1])

    allocate(tv(4))
    do i = 1, 4
        allocate(tv(i)%a(1))
        tv(i)%a(1) = i
    end do
    call check_type([1, 2, 3, 4])
    call check_type([1, 3, 2, 4], [2, 1])
    print *, "ok"
contains
    subroutine check_constant(expected, oo)
        integer, intent(in) :: expected(4)
        integer, intent(in), optional :: oo(:)
        integer, parameter :: s(4) = [1, 2, 3, 4]
        integer :: b(2,2)
        b = reshape(s, [2, 2], order=oo)
        if (any(b /= reshape(expected, [2, 2]))) error stop 1
        b = reshape([1, 2, 3, 4], [2, 2], order=oo)
        if (any(b /= reshape(expected, [2, 2]))) error stop 2
    end subroutine check_constant

    subroutine check_variable(expected, oo)
        integer, intent(in) :: expected(4)
        integer, intent(in), optional :: oo(:)
        integer :: x(4), b(2,2)
        integer, allocatable :: y(:)
        x = [1, 2, 3, 4]
        allocate(y(4))
        y = x
        b = reshape(x, [2, 2], order=oo)
        if (any(b /= reshape(expected, [2, 2]))) error stop 3
        b = reshape(y, [2, 2], order=oo)
        if (any(b /= reshape(expected, [2, 2]))) error stop 4
    end subroutine check_variable

    subroutine check_explicit(expected, oo)
        integer, intent(in) :: expected(4)
        integer, intent(in), optional :: oo(2)
        integer, parameter :: s(4) = [1, 2, 3, 4]
        integer :: b(2,2)
        b = reshape(s, [2, 2], order=oo)
        if (any(b /= reshape(expected, [2, 2]))) error stop 5
    end subroutine check_explicit

    subroutine check_associate(expected, oo)
        integer, intent(in) :: expected(4)
        integer, intent(in), optional :: oo(:)
        integer, parameter :: s(4) = [1, 2, 3, 4]
        integer :: x(4)
        x = [1, 2, 3, 4]
        associate (r => reshape(s, [2, 2], order=oo))
            if (any(r /= reshape(expected, [2, 2]))) error stop 7
        end associate
        associate (q => reshape(x, [2, 2], order=oo))
            if (any(q /= reshape(expected, [2, 2]))) error stop 8
        end associate
    end subroutine check_associate

    subroutine check_type(expected, oo)
        integer, intent(in) :: expected(4)
        integer, intent(in), optional :: oo(:)
        type(arrays_reshape_70_t) :: tb(2,2)
        integer :: k
        tb = reshape(tv, [2, 2], order=oo)
        do k = 1, 4
            if (tb(mod(k - 1, 2) + 1, (k - 1) / 2 + 1)%a(1) /= expected(k)) error stop 6
        end do
    end subroutine check_type
end program arrays_reshape_70
