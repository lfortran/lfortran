module openmp_schedule_default_chunk_01_m
    implicit none
contains
    subroutine orphaned_dynamic(a, n)
        integer, intent(in) :: n
        integer, intent(inout) :: a(n)
        integer :: i
        !$omp do schedule(dynamic)
        do i = 1, n
            a(i) = i * 2
        end do
        !$omp end do
    end subroutine orphaned_dynamic

    subroutine orphaned_guided(a, n)
        integer, intent(in) :: n
        integer, intent(inout) :: a(n)
        integer :: i
        !$omp do schedule(guided)
        do i = 1, n
            a(i) = i * 3
        end do
        !$omp end do
    end subroutine orphaned_guided

    subroutine orphaned_static(a, n)
        integer, intent(in) :: n
        integer, intent(inout) :: a(n)
        integer :: i
        !$omp do schedule(static)
        do i = 1, n
            a(i) = i * 4
        end do
        !$omp end do
    end subroutine orphaned_static
end module openmp_schedule_default_chunk_01_m

program openmp_schedule_default_chunk_01
    use iso_fortran_env, only: int64
    use openmp_schedule_default_chunk_01_m
    implicit none

    integer, parameter :: n = 100
    integer, parameter :: expected = n * (n + 1) / 2
    integer(int64), parameter :: n64 = 100_int64
    integer(int64), parameter :: expected64 = n64 * (n64 + 1_int64) / 2_int64
    integer :: i, s, a(n)
    integer(int64) :: i64, s64

    ! 1. parallel do schedule(dynamic) without chunk size (default chunk = 1)
    s = 0
    !$omp parallel do schedule(dynamic) reduction(+:s)
    do i = 1, n
        s = s + i
    end do
    !$omp end parallel do
    if (s /= expected) error stop 1

    ! 2. parallel do schedule(guided) without chunk size (default chunk = 1)
    s = 0
    !$omp parallel do schedule(guided) reduction(+:s)
    do i = 1, n
        s = s + i
    end do
    !$omp end parallel do
    if (s /= expected) error stop 2

    ! 3. parallel do schedule(static) without chunk size
    s = 0
    !$omp parallel do schedule(static) reduction(+:s)
    do i = 1, n
        s = s + i
    end do
    !$omp end parallel do
    if (s /= expected) error stop 3

    ! 4. parallel do schedule(auto) and schedule(runtime)
    s = 0
    !$omp parallel do schedule(auto) reduction(+:s)
    do i = 1, n
        s = s + i
    end do
    !$omp end parallel do
    if (s /= expected) error stop 4

    s = 0
    !$omp parallel do schedule(runtime) reduction(+:s)
    do i = 1, n
        s = s + i
    end do
    !$omp end parallel do
    if (s /= expected) error stop 5

    ! 5. Explicit chunk sizes: schedule(dynamic, 4) and schedule(guided, 2)
    s = 0
    !$omp parallel do schedule(dynamic, 4) reduction(+:s)
    do i = 1, n
        s = s + i
    end do
    !$omp end parallel do
    if (s /= expected) error stop 6

    s = 0
    !$omp parallel do schedule(guided, 2) reduction(+:s)
    do i = 1, n
        s = s + i
    end do
    !$omp end parallel do
    if (s /= expected) error stop 7

    ! 6. Worksharing do inside parallel region without chunk size
    s = 0
    !$omp parallel shared(s) private(i)
    !$omp do schedule(dynamic) reduction(+:s)
    do i = 1, n
        s = s + i
    end do
    !$omp end do
    !$omp end parallel
    if (s /= expected) error stop 8

    s = 0
    !$omp parallel shared(s) private(i)
    !$omp do schedule(guided) reduction(+:s)
    do i = 1, n
        s = s + i
    end do
    !$omp end do
    !$omp end parallel
    if (s /= expected) error stop 9

    ! 7. Orphaned do in module subroutines called from parallel region
    a = 0
    !$omp parallel shared(a)
    call orphaned_dynamic(a, n)
    !$omp end parallel
    if (sum(a) /= 2 * expected) error stop 10

    a = 0
    !$omp parallel shared(a)
    call orphaned_guided(a, n)
    !$omp end parallel
    if (sum(a) /= 3 * expected) error stop 11

    a = 0
    !$omp parallel shared(a)
    call orphaned_static(a, n)
    !$omp end parallel
    if (sum(a) /= 4 * expected) error stop 12

    ! 8. 64-bit integer loop variables with schedule(dynamic) and schedule(guided)
    s64 = 0_int64
    !$omp parallel do schedule(dynamic) reduction(+:s64)
    do i64 = 1_int64, n64
        s64 = s64 + i64
    end do
    !$omp end parallel do
    if (s64 /= expected64) error stop 13

    s64 = 0_int64
    !$omp parallel do schedule(guided) reduction(+:s64)
    do i64 = 1_int64, n64
        s64 = s64 + i64
    end do
    !$omp end parallel do
    if (s64 /= expected64) error stop 14

    print *, "ok"
end program openmp_schedule_default_chunk_01
