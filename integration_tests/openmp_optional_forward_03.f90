module openmp_optional_forward_03_mod
    implicit none
contains
    pure subroutine compute_dc(n, a, b)
        integer, intent(in) :: n
        real, allocatable, intent(out), optional :: a(:,:), b(:,:,:)
        integer :: i
        if (present(a)) allocate(a(n, 2), source=0.0)
        if (present(b)) allocate(b(n, 2, 2), source=0.0)
        do concurrent (i = 1:n)
            call store_row(i, a, b)
        end do
    contains
        pure subroutine store_row(idx, a, b)
            integer, intent(in) :: idx
            real, allocatable, intent(inout), optional :: a(:,:), b(:,:,:)
            real :: vals(2)
            vals = [real(idx), real(idx + 1)]
            if (present(a)) a(idx, :) = vals
            if (present(b)) b(idx, 1, :) = vals
        end subroutine store_row
    end subroutine compute_dc

    pure subroutine leaf_host_opt(n, out_val, side, k, tag)
        integer, intent(in) :: n
        integer, intent(out) :: out_val
        integer, intent(in), optional :: side(:)
        integer, intent(in), optional :: k
        character(len=*), intent(in), optional :: tag
        integer :: trace(2)
        trace = 0
        if (present(side)) trace(:n) = side
        out_val = sum(trace)
        if (present(k)) out_val = out_val + k
        if (present(tag)) out_val = out_val + len_trim(tag)
    end subroutine leaf_host_opt

    pure subroutine compute_host_assoc_dc(n, res, saw_side, saw_k, side, k, tag)
        integer, intent(in) :: n
        integer, intent(out) :: res(n)
        logical, intent(out) :: saw_side(n), saw_k(n)
        integer, intent(in), optional :: side(:)
        integer, intent(in), optional :: k
        character(len=*), intent(in), optional :: tag
        integer :: i
        do concurrent (i = 1:n)
            call helper(res(i), saw_side(i), saw_k(i))
        end do
    contains
        pure subroutine helper(val, hs, hk)
            integer, intent(out) :: val
            logical, intent(out) :: hs, hk
            hs = present(side)
            hk = present(k)
            call leaf_host_opt(2, val, side=side, k=k, tag=tag)
        end subroutine helper
    end subroutine compute_host_assoc_dc

    subroutine check_alloc_arr(a, is_p, is_a)
        real, allocatable, intent(inout), optional :: a(:)
        logical, intent(out) :: is_p, is_a
        is_p = present(a)
        is_a = .false.
        if (is_p) is_a = allocated(a)
    end subroutine check_alloc_arr

    real function sum_alloc_arr(a) result(res)
        real, allocatable, intent(in), optional :: a(:)
        res = -1.0
        if (present(a)) then
            if (allocated(a)) then
                res = sum(a)
            else
                res = 0.0
            end if
        end if
    end function sum_alloc_arr

    subroutine check_alloc_scalar(x, is_p, is_a, val)
        integer, allocatable, intent(inout), optional :: x
        logical, intent(out) :: is_p, is_a
        integer, intent(out) :: val
        is_p = present(x)
        is_a = .false.
        val = -1
        if (is_p) then
            is_a = allocated(x)
            if (is_a) val = x
        end if
    end subroutine check_alloc_scalar

    subroutine check_ptr_arr(p, is_p, is_a)
        real, pointer, intent(inout), optional :: p(:)
        logical, intent(out) :: is_p, is_a
        is_p = present(p)
        is_a = .false.
        if (is_p) is_a = associated(p)
    end subroutine check_ptr_arr

    subroutine test_alloc_arr_omp(a, exp_p, exp_a, exp_sum)
        real, allocatable, intent(inout), optional :: a(:)
        logical, intent(in) :: exp_p, exp_a
        real, intent(in) :: exp_sum
        logical :: is_p, is_a, direct_p
        real :: total
        integer :: i
        is_p = .not. exp_p
        is_a = .not. exp_a
        direct_p = .not. exp_p
        !$omp parallel shared(a, is_p, is_a, direct_p)
        !$omp single
        direct_p = present(a)
        call check_alloc_arr(a, is_p, is_a)
        !$omp end single
        !$omp end parallel
        if (direct_p .neqv. exp_p) error stop 10
        if (is_p .neqv. exp_p) error stop 11
        if (is_a .neqv. exp_a) error stop 12

        total = 0.0
        !$omp parallel do reduction(+:total)
        do i = 1, 4
            total = total + sum_alloc_arr(a)
        end do
        !$omp end parallel do
        if (abs(total - 4.0 * exp_sum) > 1.0e-5) error stop 13
    end subroutine test_alloc_arr_omp

    subroutine test_alloc_scalar_omp(x, exp_p, exp_a, exp_val)
        integer, allocatable, intent(inout), optional :: x
        logical, intent(in) :: exp_p, exp_a
        integer, intent(in) :: exp_val
        logical :: is_p, is_a
        integer :: val
        is_p = .not. exp_p
        is_a = .not. exp_a
        val = -99
        !$omp parallel shared(x, is_p, is_a, val)
        !$omp single
        call check_alloc_scalar(x, is_p, is_a, val)
        !$omp end single
        !$omp end parallel
        if (is_p .neqv. exp_p) error stop 20
        if (is_a .neqv. exp_a) error stop 21
        if (val /= exp_val) error stop 22
    end subroutine test_alloc_scalar_omp

    subroutine test_ptr_arr_omp(p, exp_p, exp_a)
        real, pointer, intent(inout), optional :: p(:)
        logical, intent(in) :: exp_p, exp_a
        logical :: is_p, is_a
        is_p = .not. exp_p
        is_a = .not. exp_a
        !$omp parallel shared(p, is_p, is_a)
        !$omp single
        call check_ptr_arr(p, is_p, is_a)
        !$omp end single
        !$omp end parallel
        if (is_p .neqv. exp_p) error stop 30
        if (is_a .neqv. exp_a) error stop 31
    end subroutine test_ptr_arr_omp

    subroutine test_alloc_in_single(a)
        real, allocatable, intent(out), optional :: a(:)
        !$omp parallel shared(a)
        !$omp single
        if (present(a)) then
            allocate(a(3))
            a = [10.0, 20.0, 30.0]
        end if
        !$omp end single
        !$omp end parallel
    end subroutine test_alloc_in_single
end module openmp_optional_forward_03_mod

program openmp_optional_forward_03
    use openmp_optional_forward_03_mod
    implicit none
    real, allocatable :: a2(:,:), b3(:,:,:), a1(:)
    integer, allocatable :: x
    real, pointer :: p(:) => null()
    real, target :: t(3)
    integer :: res(4)
    logical :: saw_side(4), saw_k(4)

    t = [1.0, 2.0, 3.0]

    ! 1. do concurrent calling nested pure subroutine with optional allocatable arrays
    call compute_dc(4, a=a2)
    if (.not. allocated(a2)) error stop 1
    if (abs(a2(3, 1) - 3.0) > 1.0e-5) error stop 2
    if (abs(a2(3, 2) - 4.0) > 1.0e-5) error stop 3

    call compute_dc(4, b=b3)
    if (.not. allocated(b3)) error stop 4
    if (abs(b3(2, 1, 1) - 2.0) > 1.0e-5) error stop 5
    if (abs(b3(2, 1, 2) - 3.0) > 1.0e-5) error stop 6

    deallocate(a2, b3)
    call compute_dc(4, a=a2, b=b3)
    if (abs(a2(4, 2) - 5.0) > 1.0e-5) error stop 7
    if (abs(b3(4, 1, 2) - 5.0) > 1.0e-5) error stop 8

    call compute_dc(4)

    ! 2. Optional allocatable array forwarded in parallel and parallel do
    call test_alloc_arr_omp(exp_p=.false., exp_a=.false., exp_sum=-1.0)
    call test_alloc_arr_omp(a1, exp_p=.true., exp_a=.false., exp_sum=0.0)
    allocate(a1(3), source=2.0)
    call test_alloc_arr_omp(a1, exp_p=.true., exp_a=.true., exp_sum=6.0)

    ! 3. Optional allocatable scalar forwarded in parallel
    call test_alloc_scalar_omp(exp_p=.false., exp_a=.false., exp_val=-1)
    call test_alloc_scalar_omp(x, exp_p=.true., exp_a=.false., exp_val=-1)
    allocate(x, source=42)
    call test_alloc_scalar_omp(x, exp_p=.true., exp_a=.true., exp_val=42)

    ! 4. Optional pointer array forwarded in parallel
    call test_ptr_arr_omp(exp_p=.false., exp_a=.false.)
    call test_ptr_arr_omp(p, exp_p=.true., exp_a=.false.)
    p => t
    call test_ptr_arr_omp(p, exp_p=.true., exp_a=.true.)

    ! 5. Allocation of optional allocatable inside single propagates to caller
    call test_alloc_in_single()
    deallocate(a1)
    call test_alloc_in_single(a1)
    if (.not. allocated(a1)) error stop 40
    if (abs(sum(a1) - 60.0) > 1.0e-5) error stop 41

    ! 6. Host-associated optional array, scalar, and string in nested proc inside do concurrent
    call compute_host_assoc_dc(4, res, saw_side, saw_k)
    if (any(res /= 0) .or. any(saw_side) .or. any(saw_k)) error stop 50

    call compute_host_assoc_dc(4, res, saw_side, saw_k, side=[3, 4])
    if (any(res /= 7) .or. any(.not. saw_side) .or. any(saw_k)) error stop 51

    call compute_host_assoc_dc(4, res, saw_side, saw_k, k=10, tag="abc ")
    if (any(res /= 13) .or. any(saw_side) .or. any(.not. saw_k)) error stop 52

    call compute_host_assoc_dc(4, res, saw_side, saw_k, side=[2, 5], k=10, tag="hello")
    if (any(res /= 22) .or. any(.not. saw_side) .or. any(.not. saw_k)) error stop 53

    print *, "ok"
end program openmp_optional_forward_03
