! Internal procedures accessing host variables called from OpenMP parallel
! regions (#13061).
module openmp_host_assoc_04_m
implicit none
type :: cfg_t
    integer :: offset
end type
abstract interface
    integer function int_fn_t(x)
        integer, intent(in) :: x
    end function int_fn_t
end interface
contains
integer function apply_fn(f, x)
    procedure(int_fn_t) :: f
    integer, intent(in) :: x
    apply_fn = f(x)
end function apply_fn

subroutine outer_proc_value_no_host(a)
    integer, intent(inout) :: a(64)
    integer :: i
    !$omp parallel do num_threads(4) private(i)
    do i = 1, 64
        a(i) = apply_fn(add_one, i)
    end do
    !$omp end parallel do
contains
    integer function add_one(x)
        integer, intent(in) :: x
        add_one = x + 1
    end function add_one
end subroutine outer_proc_value_no_host

subroutine unrelated_host_with_proc_value(base, res)
    integer, intent(in) :: base
    integer, intent(out) :: res
    res = apply_fn(add_base, 5)
contains
    integer function add_base(x)
        integer, intent(in) :: x
        add_base = x + base
    end function add_base
end subroutine unrelated_host_with_proc_value

subroutine outer_fixed(nrow, a)
    integer, intent(in) :: nrow
    integer, intent(inout) :: a(:)
    integer :: i, n
    n = size(a)
    !$omp parallel num_threads(4) private(i)
    !$omp do
    do i = 1, n
        call inner(i)
    end do
    !$omp end do
    !$omp end parallel
contains
    subroutine inner(idx)
        integer, intent(in) :: idx
        a(idx) = nrow + idx
    end subroutine inner
end subroutine outer_fixed

subroutine outer_with_struct(scale, cfg, a)
    integer, intent(in) :: scale
    type(cfg_t), intent(in) :: cfg
    integer, intent(inout) :: a(64)
    integer :: i
    !$omp parallel do num_threads(4) private(i)
    do i = 1, 64
        call compute(i)
    end do
    !$omp end parallel do
contains
    subroutine compute(idx)
        integer, intent(in) :: idx
        a(idx) = helper(idx)
    end subroutine compute

    integer function helper(idx)
        integer, intent(in) :: idx
        helper = idx * scale + cfg%offset
    end function helper
end subroutine outer_with_struct
end module openmp_host_assoc_04_m

program openmp_host_assoc_04
use openmp_host_assoc_04_m
implicit none
type :: local_box_t
    integer :: x
end type local_box_t
integer :: i, base, host_n, host_bias, host_sum, res
integer :: b(64), c(64), d(64), e(64)
integer, allocatable :: host_alloc(:)
type(cfg_t) :: cfg
type(local_box_t) :: box_arr(64), box_base

base = 1000
!$omp parallel do num_threads(4)
do i = 1, 64
    b(i) = prog_f(i)
end do
!$omp end parallel do
do i = 1, 64
    if (b(i) /= 1000 + 10 * i) error stop 1
end do

!$omp parallel do num_threads(4)
do i = 1, 64
    c(i) = prog_chain(i)
end do
!$omp end parallel do
do i = 1, 64
    if (c(i) /= 1000 + 20 * i) error stop 2
end do

d = 0
call outer_fixed(10, d)
do i = 1, 64
    if (d(i) /= 10 + i) error stop 3
end do

cfg%offset = 7
e = 0
call outer_with_struct(3, cfg, e)
do i = 1, 64
    if (e(i) /= 3 * i + 7) error stop 4
end do

! Verify an internal procedure that itself contains an OpenMP region
! accessing host-associated scalars and allocatable arrays in the same host.
host_n = 64
host_bias = 5
host_sum = 0
allocate(host_alloc(host_n))
host_alloc = 10
e = 0
call contained_worker(e)
do i = 1, host_n
    if (e(i) /= i + host_bias + 10) error stop 5
end do
if (host_sum /= host_n * (host_n + 1) / 2) error stop 6

! Verify local derived type construction and member access inside a copied
! internal procedure called from OpenMP, and directly inside an OpenMP region.
box_base = local_box_t(5)
!$omp parallel do num_threads(4) private(i)
do i = 1, 64
    call set_box(i)
end do
!$omp end parallel do
do i = 1, 64
    if (box_arr(i)%x /= i + 5) error stop 7
end do

!$omp parallel do num_threads(4) private(i)
do i = 1, 64
    box_arr(i) = local_box_t(box_base%x + 2 * i)
end do
!$omp end parallel do
do i = 1, 64
    if (box_arr(i)%x /= 2 * i + 5) error stop 8
end do

! Verify non-host-capturing internal procedure value in OpenMP and an unrelated
! host using a host-capturing internal procedure value in the same TU.
e = 0
call outer_proc_value_no_host(e)
do i = 1, 64
    if (e(i) /= i + 1) error stop 9
end do
call unrelated_host_with_proc_value(10, res)
if (res /= 15) error stop 10

print *, "ok"
contains
integer function prog_f(idx)
    integer, intent(in) :: idx
    prog_f = base + 10 * idx
end function prog_f

integer function prog_chain(idx)
    integer, intent(in) :: idx
    prog_chain = prog_leaf(idx)
end function prog_chain

integer function prog_leaf(idx)
    integer, intent(in) :: idx
    prog_leaf = base + 20 * idx
end function prog_leaf

subroutine set_box(idx)
    integer, intent(in) :: idx
    box_arr(idx) = local_box_t(box_base%x + idx)
end subroutine set_box

subroutine contained_worker(arr)
    integer, intent(inout) :: arr(:)
    integer :: j
    !$omp parallel do num_threads(4) reduction(+:host_sum)
    do j = 1, host_n
        arr(j) = j + host_bias + host_alloc(j)
        host_sum = host_sum + j
    end do
    !$omp end parallel do
end subroutine contained_worker
end program openmp_host_assoc_04
