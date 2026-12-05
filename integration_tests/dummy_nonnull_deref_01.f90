program dummy_nonnull_deref_01
    use dummy_nonnull_deref_01_mod
    implicit none

    integer :: i
    real(8) :: r, total
    complex(8) :: c
    logical :: flag, was_alloc
    type(point_t) :: p
    real(8) :: a(3)
    real(8), allocatable :: alloc_arr(:)
    integer, allocatable :: alloc_val

    i = 4
    r = 1.5d0
    c = cmplx(2.0d0, 5.0d0, kind=8)
    flag = .false.
    call update_scalars(i, r, c, flag)
    if (i /= 7) error stop 1
    if (abs(r - 3.0d0) > 1.0d-12) error stop 2
    if (abs(real(c) - 3.0d0) > 1.0d-12 .or. abs(aimag(c) - 3.0d0) > 1.0d-12) error stop 3
    if (.not. flag) error stop 4

    p = point_t(3.0d0, 4.0d0)
    if (abs(point_norm2(p) - 25.0d0) > 1.0d-12) error stop 5
    if (abs(poly_sum(p) - 7.0d0) > 1.0d-12) error stop 6

    a = [1.0d0, 2.0d0, 3.0d0]
    call scale_and_sum(a, 2.0d0, total)
    if (abs(total - 12.0d0) > 1.0d-12) error stop 7
    if (abs(a(1) - 2.0d0) > 1.0d-12 .or. abs(a(3) - 6.0d0) > 1.0d-12) error stop 8

    call check_allocatable(alloc_arr, alloc_val, was_alloc)
    if (was_alloc) error stop 9
    if (.not. allocated(alloc_arr) .or. .not. allocated(alloc_val)) error stop 10
    if (alloc_val /= 42) error stop 11
    call check_allocatable(alloc_arr, alloc_val, was_alloc)
    if (.not. was_alloc) error stop 12

    ! Absent optionals must not be miscompiled as nonnull
    if (check_optionals() /= 0) error stop 13
    if (check_optionals(opt_i=7) /= 1) error stop 14
    if (check_optionals(opt_r=3.5d0, opt_l=.true.) /= 6) error stop 15
    if (check_optionals(opt_p=p) /= 8) error stop 16
    if (check_optionals(opt_a=alloc_arr) /= 16) error stop 17
    if (check_optionals(opt_i=7, opt_r=3.5d0, opt_l=.true., &
                        opt_p=p, opt_a=alloc_arr) /= 31) error stop 18

    if (abs(helper_chain(p, alloc_arr) - 31.0d0) > 1.0d-12) error stop 19

    print *, "ok"
end program dummy_nonnull_deref_01
