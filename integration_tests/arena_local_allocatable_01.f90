module arena_local_allocatable_01_mod
    implicit none
contains
    subroutine fill_col(v, val)
        real(8), intent(inout) :: v(:)
        real(8), intent(in) :: val
        v = val
    end subroutine

    subroutine test_small_and_section(n, res)
        integer, intent(in) :: n
        real(8), intent(out) :: res
        real(8), allocatable :: a(:,:)
        integer :: j
        allocate(a(0:n, n))
        do j = 1, n
            call fill_col(a(0:n, j), real(j, 8))
        end do
        res = sum(a)
        deallocate(a)
        if (allocated(a)) error stop 1
    end subroutine

    subroutine test_implicit_dealloc(n, flag, res)
        integer, intent(in) :: n
        logical, intent(in) :: flag
        integer, intent(out) :: res
        integer, allocatable :: b(:)
        if (.not. flag) then
            res = -1
            return
        end if
        allocate(b(n))
        b = 7
        res = sum(b)
        ! Intentionally no explicit deallocate(b): must be reclaimed cleanly on exit
    end subroutine

    subroutine test_large_fallback(n, res)
        integer, intent(in) :: n
        real(8), intent(out) :: res
        real(8), allocatable :: big(:)
        allocate(big(n))
        big = 1.5d0
        res = sum(big)
        deallocate(big)
    end subroutine
end module

program arena_local_allocatable_01
    use arena_local_allocatable_01_mod
    implicit none
    real(8) :: r
    integer :: ir

    call test_small_and_section(5, r)
    ! 6 rows * (1+2+3+4+5) = 90.0
    if (abs(r - 90.0d0) > 1.0d-12) error stop 2

    call test_implicit_dealloc(10, .false., ir)
    if (ir /= -1) error stop 3

    call test_implicit_dealloc(10, .true., ir)
    if (ir /= 70) error stop 4

    ! Exceeds 4KB stack buffer -> exercises lazy arena fallback
    call test_large_fallback(2000, r)
    if (abs(r - 3000.0d0) > 1.0d-12) error stop 5

    print *, "ok"
end program
