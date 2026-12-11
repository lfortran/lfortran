module openmp_143_mod
    implicit none
    integer, private :: hidden_n = 2
contains
    subroutine use_bo_hidden(bo, x)
        integer, intent(in) :: bo(hidden_n, 2)
        real(8), intent(inout) :: x(bo(1, 1))
        x(1) = 3.0d0
        x(bo(1, 1)) = 4.0d0
    end subroutine use_bo_hidden
end module openmp_143_mod

program openmp_143
    use openmp_143_mod, only: use_bo_hidden
    implicit none
    integer :: bo(2, 2), i, n
    integer, target :: bo_t(0:1, 0:1)
    integer, pointer :: bo_ptr(:, :)
    integer, allocatable :: bo1(:), bo2(:, :)
    real(8), allocatable :: x_ptr(:)

    bo(1, 1) = 4
    bo(2, 1) = 5
    bo(1, 2) = 6
    bo(2, 2) = 7
    n = 2

    !$omp parallel do shared(bo, n) private(i)
    do i = 1, 2
        block
            real(8), allocatable :: xdat(:)
            allocate(xdat(4))
            xdat = 0.0d0
            call use_bo(bo, xdat)
            if (xdat(1) /= 1.0d0) error stop 1
            if (xdat(4) /= 2.0d0) error stop 2

            xdat = 0.0d0
            call use_bo_dyn(n, bo, xdat)
            if (xdat(1) /= 1.5d0) error stop 3
            if (xdat(4) /= 2.5d0) error stop 4

            xdat = 0.0d0
            call use_bo_hidden(bo, xdat)
            if (xdat(1) /= 3.0d0) error stop 5
            if (xdat(4) /= 4.0d0) error stop 6
            deallocate(xdat)
        end block
    end do
    !$omp end parallel do

    ! Non-OpenMP pointer actual with non-default lower bounds passed to
    ! explicit-shape dummy whose element sizes another dummy argument.
    bo_t(0, 0) = 4
    bo_t(1, 0) = 99
    bo_t(0, 1) = 99
    bo_t(1, 1) = 99
    bo_ptr => bo_t
    allocate(x_ptr(4))
    x_ptr = 0.0d0
    call use_bo(bo_ptr, x_ptr)
    if (x_ptr(1) /= 1.0d0) error stop 7
    if (x_ptr(4) /= 2.0d0) error stop 8

    ! Pointer actual with non-default lower bounds passed to callee whose
    ! dummy shape references a module-private symbol (bo(1, 1) must be
    ! bo_t(0, 0) = 4, not bo_t(1, 1) = 99).
    x_ptr = 0.0d0
    call use_bo_hidden(bo_ptr, x_ptr)
    if (x_ptr(1) /= 3.0d0) error stop 9
    if (x_ptr(4) /= 4.0d0) error stop 10

    ! Rank-changing sequence association (1D allocatable -> 2D dummy with
    ! module-private extent).
    allocate(bo1(4))
    bo1 = [4, 99, 99, 99]
    x_ptr = 0.0d0
    call use_bo_hidden(bo1, x_ptr)
    if (x_ptr(1) /= 3.0d0) error stop 11
    if (x_ptr(4) /= 4.0d0) error stop 12
    deallocate(bo1)

    ! Same-rank reshaped sequence association (4x1 allocatable -> 2x2 dummy
    ! with module-private extent).
    allocate(bo2(4, 1))
    bo2 = reshape([4, 99, 99, 99], [4, 1])
    x_ptr = 0.0d0
    call use_bo_hidden(bo2, x_ptr)
    if (x_ptr(1) /= 3.0d0) error stop 13
    if (x_ptr(4) /= 4.0d0) error stop 14
    deallocate(bo2)

    deallocate(x_ptr)

    print *, "ok"
contains
    subroutine use_bo(bo, x)
        integer, intent(in) :: bo(2, 2)
        real(8), intent(inout) :: x(bo(1, 1))
        x(1) = 1.0d0
        x(bo(1, 1)) = 2.0d0
    end subroutine use_bo

    subroutine use_bo_dyn(m, bo, x)
        integer, intent(in) :: m
        integer, intent(in) :: bo(m, 2)
        real(8), intent(inout) :: x(bo(1, 1))
        x(1) = 1.5d0
        x(bo(1, 1)) = 2.5d0
    end subroutine use_bo_dyn
end program openmp_143
