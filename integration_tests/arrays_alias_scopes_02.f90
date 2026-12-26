! Elements of array components next to elements of variables: the compiler may
! assume that they differ only where no other name can give access to them.
! MOVE_ALLOC is tested in arrays_alias_scopes_03: it turns the assumptions off.
module arrays_alias_scopes_02_mod
    implicit none
    type :: box
        real(8), allocatable :: w(:,:), f(:)
        integer, allocatable :: k(:)
        integer, pointer :: p(:) => null()
    end type
contains
    subroutine sums(b, s)
        type(box), intent(in) :: b
        real(8), intent(out) :: s(:)
        integer :: i, j
        associate (f => b%f)
            do i = 1, size(s)
                s(i) = 0
                do j = 1, size(f)
                    if (btest(b%k(i), pos=j)) then
                        s(i) = s(i) - b%w(j,i)*f(j)
                    else
                        s(i) = s(i) + b%w(j,i)*f(j)
                    end if
                end do
            end do
        end associate
    end subroutine

    ! A pointer component is associated with a dummy argument
    subroutine set(x, b, y)
        integer, target, intent(inout) :: x(:)
        type(box), intent(inout) :: b
        integer, intent(inout) :: y(:)
        b%p => x
        b%p(2) = b%p(2) + 1
        x(2) = 2*x(2)
        y(2) = y(2) + b%p(2)
        b%p(2) = b%p(2) + 1
        y(2) = y(2) + x(2)
    end subroutine

    subroutine through_target(r)
        integer, intent(out) :: r
        integer :: v(4), y(4), i
        type(box) :: b
        v = 1
        y = 0
        do i = 1, 3
            v(2) = v(2) + 1
            call set(v, b, y)
            v(2) = v(2) + 1
        end do
        r = 1000*y(2) + v(2)
    end subroutine

    ! A pointer to a variable or to a component
    subroutine either(b, y, r)
        type(box), intent(inout), target :: b
        integer, intent(inout) :: y(:)
        integer, intent(out) :: r
        integer, target :: v(4)
        integer, pointer :: q(:)
        integer :: i
        v = 1
        r = 0
        do i = 1, 4
            q => v
            if (mod(i, 2) == 0) q => b%k
            q(3) = i
            v(3) = v(3) + 1
            b%k(3) = b%k(3) + 1
            y(3) = y(3) + q(3)
            r = 10*r + q(3)
        end do
    end subroutine
end module

program arrays_alias_scopes_02
    use arrays_alias_scopes_02_mod
    implicit none
    type(box) :: b
    real(8) :: s(2,3)
    integer :: r, y(4)

    allocate(b%w(2,3), b%f(2), b%k(3))
    b%w = reshape([1d0, 2d0, 3d0, 4d0, 5d0, 6d0], [2, 3])
    b%f = [10d0, 100d0]
    b%k = [0, 2, 4]
    s = -1
    call sums(b, s(2,:))
    if (any(s(1,:) /= -1)) error stop
    if (any(abs(s(2,:) - [210d0, 370d0, -550d0]) > 1d-10)) error stop

    call through_target(r)
    if (r /= 151050) error stop

    b%k(3) = 0
    y = 0
    call either(b, y, r)
    if (r /= 2345) error stop
    if (any(y /= [0, 0, 14, 0])) error stop
    print *, "ok"
end program
