module openmp_orphaned_do_01_m
    implicit none
    integer :: mod_a(100)
    integer :: mod_sum
contains
    subroutine work_mod()
        integer :: i
        !$omp do
        do i = 1, 100
            mod_a(i) = i
        end do
        !$omp end do
    end subroutine work_mod

    subroutine work_static(a, n)
        integer, intent(in) :: n
        integer, intent(inout) :: a(n)
        integer :: i
        !$omp do schedule(static, 5)
        do i = 1, n
            a(i) = i * 2
        end do
        !$omp end do
    end subroutine work_static

    subroutine work_dynamic(a, n)
        integer, intent(in) :: n
        integer, intent(inout) :: a(n)
        integer :: i
        !$omp do schedule(dynamic, 3)
        do i = 1, n
            a(i) = i * 3
        end do
        !$omp end do
    end subroutine work_dynamic

    subroutine work_guided(a, n)
        integer, intent(in) :: n
        integer, intent(inout) :: a(n)
        integer :: i
        !$omp do schedule(guided, 2)
        do i = 1, n
            a(i) = i * 4
        end do
        !$omp end do
    end subroutine work_guided

    subroutine work_reduction(n)
        integer, intent(in) :: n
        integer :: i
        !$omp do reduction(+:mod_sum)
        do i = 1, n
            mod_sum = mod_sum + i
        end do
        !$omp end do
    end subroutine work_reduction

    subroutine work_nowait(a, b, n)
        integer, intent(in) :: n
        integer, intent(inout) :: a(n), b(n)
        integer :: i
        !$omp do
        do i = 1, n
            a(i) = i + 1
        end do
        !$omp end do nowait
        !$omp do schedule(dynamic, 4)
        do i = 1, n
            b(i) = i + 2
        end do
        !$omp end do nowait
    end subroutine work_nowait

    integer function helper(i) result(r)
        integer, intent(in) :: i
        r = i * 2
    end function helper

    integer function compute_outside_parallel(n) result(s)
        integer, intent(in) :: n
        integer :: i, t
        t = helper(n)
        s = 0
        !$omp do
        do i = 1, n
            s = s + i
        end do
        !$omp end do
        s = s + t
    end function compute_outside_parallel

    subroutine work_nested_host(a, n, factor)
        integer, intent(in) :: n, factor
        integer, intent(inout) :: a(n)
        integer :: i, j, acc
        !$omp do
        do i = 1, n
            if (i > 0) then
                acc = 0
                do j = 1, 2
                    acc = acc + scale_val(i)
                end do
                a(i) = acc
            end if
        end do
        !$omp end do
    contains
        integer function scale_val(k) result(r)
            integer, intent(in) :: k
            r = k * factor
        end function scale_val
    end subroutine work_nested_host
end module openmp_orphaned_do_01_m

subroutine work_ext(a, n)
    implicit none
    integer, intent(in) :: n
    integer, intent(inout) :: a(n)
    integer :: i
    !$omp do
    do i = 1, n
        a(i) = i
    end do
    !$omp end do
end subroutine work_ext

program openmp_orphaned_do_01
    use openmp_orphaned_do_01_m
    implicit none
    interface
        subroutine work_ext(a, n)
            integer, intent(in) :: n
            integer, intent(inout) :: a(n)
        end subroutine work_ext
    end interface

    integer, parameter :: n = 100
    integer :: a(n), b(n), res, expected_sum

    expected_sum = n * (n + 1) / 2

    ! 1. Module procedure writing module array, called inside parallel
    mod_a = 0
    !$omp parallel
    call work_mod()
    !$omp end parallel
    if (sum(mod_a) /= expected_sum) error stop 1

    ! 2. External subroutine with dummy array, called inside parallel
    a = 0
    !$omp parallel
    call work_ext(a, n)
    !$omp end parallel
    if (sum(a) /= expected_sum) error stop 2

    ! 3. Schedule(static, 5), schedule(dynamic, 3), schedule(guided, 2)
    a = 0
    !$omp parallel
    call work_static(a, n)
    !$omp end parallel
    if (sum(a) /= 2 * expected_sum) error stop 3

    a = 0
    !$omp parallel
    call work_dynamic(a, n)
    !$omp end parallel
    if (sum(a) /= 3 * expected_sum) error stop 4

    a = 0
    !$omp parallel
    call work_guided(a, n)
    !$omp end parallel
    if (sum(a) /= 4 * expected_sum) error stop 5

    ! 4. Orphaned do with reduction(+:mod_sum)
    mod_sum = 0
    !$omp parallel
    call work_reduction(n)
    !$omp end parallel
    if (mod_sum /= expected_sum) error stop 6

    ! 5. Orphaned do with nowait (both default and scheduled)
    a = 0
    b = 0
    !$omp parallel
    call work_nowait(a, b, n)
    !$omp end parallel
    if (sum(a) /= expected_sum + n) error stop 7
    if (sum(b) /= expected_sum + 2 * n) error stop 8

    ! 6. Orphaned do called outside any parallel region (single thread)
    res = compute_outside_parallel(10)
    if (res /= 75) error stop 9

    a = 0
    call work_dynamic(a, 10)
    if (sum(a) /= 3 * 55) error stop 10

    ! 7. Orphaned do with nested if and do loop calling host-associated procedure
    a = 0
    !$omp parallel
    call work_nested_host(a, n, 3)
    !$omp end parallel
    if (sum(a) /= 6 * expected_sum) error stop 11

    a = 0
    call work_nested_host(a, 10, 3)
    if (sum(a) /= 6 * 55) error stop 12

    print *, "ok"
end program openmp_orphaned_do_01
