module openmp_optional_present_01_m
    implicit none
    type :: box_t
        integer :: val = 0
    end type
contains
    subroutine opt_scalar_do(cnt, k)
        integer, intent(out) :: cnt
        integer, intent(in), optional :: k
        integer :: i
        cnt = 0
        !$omp parallel do reduction(+:cnt)
        do i = 1, 4
            if (present(k)) then
                cnt = cnt + k
            else
                cnt = cnt + 1
            end if
        end do
        !$omp end parallel do
    end subroutine

    subroutine opt_scalar_shared(is_pres, k)
        logical, intent(out) :: is_pres
        integer, intent(inout), optional :: k
        is_pres = .false.
        !$omp parallel default(none) shared(k, is_pres)
        !$omp single
        is_pres = present(k)
        if (present(k)) then
            k = k + 10
        end if
        !$omp end single
        !$omp end parallel
    end subroutine

    subroutine opt_array_parallel(is_pres, total, pot)
        logical, intent(out) :: is_pres
        real(8), intent(out) :: total
        real(8), intent(in), optional :: pot(:, :)
        integer :: i, j
        is_pres = .false.
        total = 0.0d0
        !$omp parallel default(none) shared(pot, is_pres, total) private(i, j)
        !$omp single
        is_pres = present(pot)
        if (present(pot)) then
            do j = lbound(pot, 2), ubound(pot, 2)
                do i = lbound(pot, 1), ubound(pot, 1)
                    total = total + pot(i, j)
                end do
            end do
        end if
        !$omp end single
        !$omp end parallel
    end subroutine

    subroutine opt_array_parallel_do(total, pot)
        real(8), intent(out) :: total
        real(8), intent(in), optional :: pot(:, :)
        integer :: j
        total = 0.0d0
        !$omp parallel do reduction(+:total)
        do j = 1, 3
            if (present(pot)) then
                total = total + pot(1, j) + pot(2, j)
            else
                total = total + 1.0d0
            end if
        end do
        !$omp end parallel do
    end subroutine

    subroutine opt_task_scalar(is_pres, k)
        logical, intent(out) :: is_pres
        integer, intent(inout), optional :: k
        integer :: val
        is_pres = .false.
        val = 0
        !$omp parallel shared(is_pres, val, k)
        !$omp single
        !$omp task shared(is_pres, val, k)
        is_pres = present(k)
        if (present(k)) val = k
        !$omp end task
        !$omp taskwait
        !$omp end single
        !$omp end parallel
        if (is_pres .and. val /= 7) error stop 20
    end subroutine

    subroutine opt_task_array(is_pres, total, pot)
        logical, intent(out) :: is_pres
        real(8), intent(out) :: total
        real(8), intent(in), optional :: pot(:, :)
        integer :: i, j
        is_pres = .false.
        total = 0.0d0
        !$omp parallel shared(is_pres, total, pot)
        !$omp single
        !$omp task shared(is_pres, total, pot) private(i, j)
        is_pres = present(pot)
        if (present(pot)) then
            do j = lbound(pot, 2), ubound(pot, 2)
                do i = lbound(pot, 1), ubound(pot, 1)
                    total = total + pot(i, j)
                end do
            end do
        end if
        !$omp end task
        !$omp taskwait
        !$omp end single
        !$omp end parallel
    end subroutine

    subroutine opt_struct_parallel(is_pres, out_val, b)
        logical, intent(out) :: is_pres
        integer, intent(out) :: out_val
        type(box_t), intent(in), optional :: b
        is_pres = .false.
        out_val = -1
        !$omp parallel default(none) shared(is_pres, out_val, b)
        !$omp single
        is_pres = present(b)
        if (present(b)) out_val = b%val
        !$omp end single
        !$omp end parallel
    end subroutine

    subroutine opt_string_parallel(is_pres, nlen, s)
        logical, intent(out) :: is_pres
        integer, intent(out) :: nlen
        character(len=*), intent(in), optional :: s
        is_pres = .false.
        nlen = -1
        !$omp parallel default(none) shared(is_pres, nlen, s)
        !$omp single
        is_pres = present(s)
        if (present(s)) nlen = len_trim(s)
        !$omp end single
        !$omp end parallel
    end subroutine

    subroutine opt_explicit_array(is_pres, total, n, v)
        logical, intent(out) :: is_pres
        real(8), intent(out) :: total
        integer, intent(in) :: n
        real(8), intent(in), optional :: v(n)
        integer :: i
        is_pres = .false.
        total = 0.0d0
        !$omp parallel default(none) shared(is_pres, total, n, v) private(i)
        !$omp single
        is_pres = present(v)
        if (present(v)) then
            do i = 1, n
                total = total + v(i)
            end do
        end if
        !$omp end single
        !$omp end parallel
    end subroutine
end module

program openmp_optional_present_01
    use openmp_optional_present_01_m
    implicit none
    integer :: c, x, nlen
    logical :: is_pres
    real(8) :: total
    real(8), pointer :: p(:, :) => null()
    real(8), allocatable :: a(:, :)
    real(8), target :: arr(2, 3)
    type(box_t) :: b

    ! 1. Optional scalar in parallel do: absent and present
    call opt_scalar_do(c)
    if (c /= 4) error stop 1
    call opt_scalar_do(c, 3)
    if (c /= 12) error stop 2

    ! 2. Optional intent(inout) scalar in parallel shared: absent and present
    call opt_scalar_shared(is_pres)
    if (is_pres) error stop 3
    x = 5
    call opt_scalar_shared(is_pres, x)
    if (.not. is_pres .or. x /= 15) error stop 4

    ! 3. Optional assumed-shape array: omitted
    call opt_array_parallel(is_pres, total)
    if (is_pres .or. abs(total) > 1.0d-12) error stop 5

    ! 4. Optional assumed-shape array: disassociated pointer
    call opt_array_parallel(is_pres, total, p)
    if (is_pres .or. abs(total) > 1.0d-12) error stop 6

    ! 5. Optional assumed-shape array: unallocated allocatable
    call opt_array_parallel(is_pres, total, a)
    if (is_pres .or. abs(total) > 1.0d-12) error stop 7

    ! 6. Optional assumed-shape array: present regular array & associated pointer
    arr = reshape([1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0], [2, 3])
    call opt_array_parallel(is_pres, total, arr)
    if (.not. is_pres .or. abs(total - 21.0d0) > 1.0d-12) error stop 8
    p => arr
    call opt_array_parallel(is_pres, total, p)
    if (.not. is_pres .or. abs(total - 21.0d0) > 1.0d-12) error stop 9

    ! 7. Optional assumed-shape array in parallel do: omitted, null ptr, present
    call opt_array_parallel_do(total)
    if (abs(total - 3.0d0) > 1.0d-12) error stop 10
    nullify(p)
    call opt_array_parallel_do(total, p)
    if (abs(total - 3.0d0) > 1.0d-12) error stop 11
    call opt_array_parallel_do(total, arr)
    if (abs(total - 21.0d0) > 1.0d-12) error stop 12

    ! 8. Optional intent(inout) scalar in nested task firstprivate: absent and present
    call opt_task_scalar(is_pres)
    if (is_pres) error stop 13
    x = 7
    call opt_task_scalar(is_pres, x)
    if (.not. is_pres) error stop 14

    ! 9. Optional assumed-shape array in nested task: omitted, null ptr, present
    call opt_task_array(is_pres, total)
    if (is_pres .or. abs(total) > 1.0d-12) error stop 15
    call opt_task_array(is_pres, total, p)
    if (is_pres .or. abs(total) > 1.0d-12) error stop 16
    call opt_task_array(is_pres, total, arr)
    if (.not. is_pres .or. abs(total - 21.0d0) > 1.0d-12) error stop 17

    ! 10. Optional derived type: omitted and present
    call opt_struct_parallel(is_pres, x)
    if (is_pres .or. x /= -1) error stop 18
    b%val = 42
    call opt_struct_parallel(is_pres, x, b)
    if (.not. is_pres .or. x /= 42) error stop 19

    ! 11. Optional assumed-length string: omitted and present
    call opt_string_parallel(is_pres, nlen)
    if (is_pres .or. nlen /= -1) error stop 21
    call opt_string_parallel(is_pres, nlen, "hello  ")
    if (.not. is_pres .or. nlen /= 5) error stop 22

    ! 12. Optional explicit-shape array: omitted and present
    call opt_explicit_array(is_pres, total, 3)
    if (is_pres .or. abs(total) > 1.0d-12) error stop 23
    call opt_explicit_array(is_pres, total, 3, [1.0d0, 2.0d0, 3.0d0])
    if (.not. is_pres .or. abs(total - 6.0d0) > 1.0d-12) error stop 24

    print *, "ok"
end program
