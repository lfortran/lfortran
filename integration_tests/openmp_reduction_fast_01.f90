! With `--fast` each thread adds its partial sums to the shared variables with
! atomic operations. None of these updates may be lost when threads collide.
module openmp_reduction_fast_01_mod
    implicit none
contains

    subroutine sums(n, x4, x8, i4, i8, r4, r8)
        integer, intent(in) :: n
        real(4), intent(in) :: x4(:)
        real(8), intent(in) :: x8(:)
        integer(4), intent(out) :: i4
        integer(8), intent(out) :: i8
        real(4), intent(out) :: r4
        real(8), intent(out) :: r8
        integer :: i
        i4 = 1
        i8 = 2_8
        r4 = 3.0
        r8 = 4.0d0
!$omp parallel do num_threads(4) private(i) reduction(+:i4,i8,r4,r8)
        do i = 1, n
            i4 = i4 + 1
            i8 = i8 + 2_8
            r4 = r4 + x4(i)
            r8 = r8 + x8(i)
        end do
!$omp end parallel do
    end subroutine

    subroutine updates(n, r4, r8)
        integer, intent(in) :: n
        real(4), intent(out) :: r4
        real(8), intent(out) :: r8
        integer :: i
        r4 = 0.0
        r8 = 0.0d0
!$omp parallel do num_threads(4) private(i) shared(r4, r8)
        do i = 1, n
!$omp atomic
            r4 = r4 + 1.0
!$omp atomic
            r8 = r8 + 2.0d0
        end do
!$omp end parallel do
    end subroutine

end module

program openmp_reduction_fast_01
    use openmp_reduction_fast_01_mod, only: sums, updates
    implicit none
    integer, parameter :: n = 40, repeats = 20000
    real(4) :: x4(n), r4
    real(8) :: x8(n), r8
    integer(4) :: i4
    integer(8) :: i8
    integer :: k

    x4 = 0.5
    x8 = 0.25d0
    do k = 1, repeats
        call sums(n, x4, x8, i4, i8, r4, r8)
        if (i4 /= n + 1) error stop 1
        if (i8 /= 2_8*n + 2_8) error stop 2
        if (r4 /= 0.5*n + 3.0) error stop 3
        if (r8 /= 0.25d0*n + 4.0d0) error stop 4
    end do

    call updates(100000, r4, r8)
    if (r4 /= 100000.0) error stop 5
    if (r8 /= 200000.0d0) error stop 6
    print *, "ok"
end program
