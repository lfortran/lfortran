! Scalar operands of array expressions that read an array element or a
! component: they are evaluated before any element of the target is defined.
module array_op_scalar_operand_01_mod
    implicit none
    type :: state
        real(8), allocatable :: g(:,:), rho(:)
        real(8), pointer :: p(:) => null()
        real(8) :: scale
    end type
contains
    subroutine divide(s, skip)
        type(state), intent(inout) :: s
        integer, intent(in) :: skip
        integer :: j
        associate (g => s%g, rho => s%rho)
            do j = 1, size(rho)
                if (j == skip) then
                    g(:,j) = 0
                else
                    g(:,j) = g(:,j)/rho(j)
                end if
            end do
        end associate
    end subroutine

    ! The operand is an element of the target
    subroutine normalize(a, j)
        real(8), intent(inout) :: a(:,:)
        integer, intent(in) :: j
        a(:,j) = a(:,j)/a(2,j)
    end subroutine

    subroutine fill(a, i)
        real(8), intent(inout) :: a(:)
        integer, intent(in) :: i
        a = a(i)
        a(:) = a(:) + 2*a(i)
    end subroutine

    ! The operand is a component that is associated with the target
    subroutine through_pointer(s)
        type(state), intent(inout) :: s
        s%p(:) = s%p(:)*s%p(1) + s%scale
    end subroutine

    subroutine empty(a, c, n)
        real(8), intent(inout) :: a(:)
        real(8), intent(in) :: c(:)
        integer, intent(in) :: n
        if (n > 0) a(1:n) = a(1:n)*c(n)
        a(n+1:n) = a(n+1:n)*c(1)
    end subroutine
end module

program array_op_scalar_operand_01
    use array_op_scalar_operand_01_mod
    implicit none
    type(state), target :: s
    real(8), target :: t(4)
    real(8) :: a(3,2)
    integer :: i

    allocate(s%g(3,3), s%rho(3))
    s%g = reshape([(1d0*i, i=1,9)], [3,3])
    s%rho = [2d0, 4d0, 8d0]
    call divide(s, 2)
    if (any(abs(s%g(:,1) - [0.5d0, 1d0, 1.5d0]) > 1d-12)) error stop
    if (any(s%g(:,2) /= 0)) error stop
    if (any(abs(s%g(:,3) - [0.875d0, 1d0, 1.125d0]) > 1d-12)) error stop

    a = reshape([(1d0*i, i=1,6)], [3,2])
    call normalize(a, 1)
    if (any(abs(a(:,1) - [0.5d0, 1d0, 1.5d0]) > 1d-12)) error stop
    if (any(abs(a(:,2) - [4d0, 5d0, 6d0]) > 1d-12)) error stop
    call normalize(a(3:1:-1,:), 2)
    if (any(abs(a(:,2) - [0.8d0, 1d0, 1.2d0]) > 1d-12)) error stop

    t = [1d0, 2d0, 3d0, 4d0]
    call fill(t, 3)
    if (any(abs(t - 9) > 1d-12)) error stop
    t = [2d0, 2d0, 3d0, 4d0]
    s%p => t
    s%scale = 1
    call through_pointer(s)
    if (any(abs(t - [5d0, 5d0, 7d0, 9d0]) > 1d-12)) error stop
    call empty(t, [3d0, 2d0], 0)
    if (any(abs(t - [5d0, 5d0, 7d0, 9d0]) > 1d-12)) error stop
    call empty(t, [3d0, 2d0], 2)
    if (any(abs(t - [10d0, 10d0, 7d0, 9d0]) > 1d-12)) error stop
    print *, "ok"
end program
