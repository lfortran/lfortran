module forall_associate_01_mod
    implicit none
    type :: params
        real(8), allocatable :: a(:,:)
        real(8), allocatable :: b(:,:)
    end type
contains
    subroutine non_aliasing_struct(p, x, t)
        type(params), intent(in) :: p
        real(8), intent(in) :: x
        real(8), intent(inout) :: t(4,4)
        integer :: i, j
        associate (q => p)
            forall (i=1:4, j=1:4) t(i,j) = t(i,j) + x * q%a(i,j)
        end associate
    end subroutine

    subroutine non_aliasing_component(p, x, t)
        type(params), intent(in) :: p
        real(8), intent(in) :: x
        real(8), intent(inout) :: t(4,4)
        integer :: i, j
        associate (a => p%a)
            forall (i=1:4, j=1:4) t(i,j) = t(i,j) + x * a(i,j)
        end associate
    end subroutine

    subroutine non_aliasing_chained(p, x, t)
        type(params), intent(in) :: p
        real(8), intent(in) :: x
        real(8), intent(inout) :: t(4,4)
        integer :: i, j
        associate (q1 => p)
            associate (q2 => q1)
                forall (i=1:4, j=1:4) t(i,j) = t(i,j) + x * q2%a(i,j)
            end associate
        end associate
    end subroutine

    subroutine non_aliasing_expr_selector(x, t)
        real(8), intent(in) :: x
        real(8), intent(inout) :: t(4)
        integer :: i
        associate (s => x + 1.0d0)
            forall (i=1:4) t(i) = t(i) + s
        end associate
    end subroutine

    subroutine non_aliasing_disjoint_components(p)
        type(params), intent(inout) :: p
        integer :: i, j
        associate (a => p%a, b => p%b)
            forall (i=1:4, j=1:4) b(i,j) = a(5-i, 5-j)
        end associate
    end subroutine

    subroutine self_aliasing_associate(t)
        real(8), intent(inout) :: t(:)
        integer :: i, n
        n = size(t)
        associate (u => t)
            forall (i=2:n) u(i) = u(i-1)
        end associate
    end subroutine

    subroutine same_index_inplace(t)
        real(8), intent(inout) :: t(:)
        integer :: i, n
        n = size(t)
        associate (u => t)
            forall (i=1:n) t(i) = u(i) + 1.0d0
            forall (i=1:n) u(i) = u(i) + 2.0d0
        end associate
    end subroutine
end module

program forall_associate_01
    use forall_associate_01_mod
    implicit none
    type(params) :: p
    real(8) :: t(4,4), v(5), v4(4)
    integer :: i, j

    allocate(p%a(4,4), p%b(4,4))
    do j = 1, 4
        do i = 1, 4
            p%a(i,j) = dble(i + 10 * j)
            p%b(i,j) = 0.0d0
        end do
    end do

    ! 1. Non-aliasing struct, component, chained
    t = 1.0d0
    call non_aliasing_struct(p, 2.0d0, t)
    if (any(abs(t - (1.0d0 + 2.0d0 * p%a)) > 1d-12)) error stop 1

    t = 1.0d0
    call non_aliasing_component(p, 3.0d0, t)
    if (any(abs(t - (1.0d0 + 3.0d0 * p%a)) > 1d-12)) error stop 2

    t = 1.0d0
    call non_aliasing_chained(p, 4.0d0, t)
    if (any(abs(t - (1.0d0 + 4.0d0 * p%a)) > 1d-12)) error stop 3

    ! 2. Expression selector
    v4 = [1.0d0, 2.0d0, 3.0d0, 4.0d0]
    call non_aliasing_expr_selector(5.0d0, v4)
    if (any(abs(v4 - [7.0d0, 8.0d0, 9.0d0, 10.0d0]) > 1d-12)) error stop 4

    ! 3. Disjoint components through associate
    call non_aliasing_disjoint_components(p)
    do j = 1, 4
        do i = 1, 4
            if (abs(p%b(i,j) - p%a(5-i, 5-j)) > 1d-12) error stop 5
        end do
    end do

    ! 4. Self-aliasing through the same associate name
    v = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0]
    call self_aliasing_associate(v)
    if (any(abs(v - [1.0d0, 1.0d0, 2.0d0, 3.0d0, 4.0d0]) > 1d-12)) error stop 6

    ! 5. Same-index in-place
    v = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0]
    call same_index_inplace(v)
    if (any(abs(v - [4.0d0, 5.0d0, 6.0d0, 7.0d0, 8.0d0]) > 1d-12)) error stop 7

    print *, "PASS"
end program
