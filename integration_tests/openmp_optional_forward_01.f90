module openmp_optional_forward_01_callee
    implicit none

    type :: cfg_t
        integer :: id = 0
        real(8) :: scale = 1.0d0
    end type

contains
    subroutine sub_callee(eps, arr, saw_eps, saw_arr, eps_val, arr_sum)
        real(8), intent(in), optional :: eps
        real(8), intent(in), optional :: arr(:)
        logical, intent(out) :: saw_eps, saw_arr
        real(8), intent(out) :: eps_val, arr_sum
        saw_eps = present(eps)
        saw_arr = present(arr)
        eps_val = 0.0d0
        arr_sum = 0.0d0
        if (saw_eps) eps_val = eps
        if (saw_arr) arr_sum = sum(arr)
    end subroutine

    real(8) function fun_callee(eps, arr) result(res)
        real(8), intent(in), optional :: eps
        real(8), intent(in), optional :: arr(:)
        res = 0.0d0
        if (present(eps)) res = res + eps
        if (present(arr)) res = res + sum(arr)
    end function

    subroutine extra_callee(label, cfg, saw_label, saw_cfg, label_len, cfg_id)
        character(len=*), intent(in), optional :: label
        type(cfg_t), intent(in), optional :: cfg
        logical, intent(out) :: saw_label, saw_cfg
        integer, intent(out) :: label_len, cfg_id
        saw_label = present(label)
        saw_cfg = present(cfg)
        label_len = 0
        cfg_id = -1
        if (saw_label) label_len = len(label)
        if (saw_cfg) cfg_id = cfg%id
    end subroutine
end module

module openmp_optional_forward_01_caller
    use openmp_optional_forward_01_callee, only: cfg_t, sub_callee, fun_callee, extra_callee
    implicit none
contains
    subroutine forward_parallel(filter_eps, filter_arr, exp_eps, exp_arr, exp_eps_val, exp_arr_sum)
        real(8), intent(in), optional :: filter_eps
        real(8), intent(in), optional :: filter_arr(:)
        logical, intent(in) :: exp_eps, exp_arr
        real(8), intent(in) :: exp_eps_val, exp_arr_sum
        logical :: saw_eps, saw_arr
        real(8) :: eps_val, arr_sum
        saw_eps = .not. exp_eps
        saw_arr = .not. exp_arr
        eps_val = -1.0d0
        arr_sum = -1.0d0
        !$omp parallel default(none) shared(filter_eps, filter_arr, saw_eps, saw_arr, eps_val, arr_sum)
        !$omp single
        call sub_callee(eps=filter_eps, arr=filter_arr, saw_eps=saw_eps, saw_arr=saw_arr, &
            eps_val=eps_val, arr_sum=arr_sum)
        !$omp end single
        !$omp end parallel
        if (saw_eps .neqv. exp_eps) error stop 1
        if (saw_arr .neqv. exp_arr) error stop 2
        if (abs(eps_val - exp_eps_val) > 1.0d-12) error stop 3
        if (abs(arr_sum - exp_arr_sum) > 1.0d-12) error stop 4
    end subroutine

    subroutine forward_parallel_do_func(filter_eps, filter_arr, exp_total)
        real(8), intent(in), optional :: filter_eps
        real(8), intent(in), optional :: filter_arr(:)
        real(8), intent(in) :: exp_total
        real(8) :: total
        integer :: i
        total = 0.0d0
        !$omp parallel do reduction(+:total)
        do i = 1, 4
            total = total + fun_callee(eps=filter_eps, arr=filter_arr)
        end do
        !$omp end parallel do
        if (abs(total - exp_total) > 1.0d-12) error stop 5
    end subroutine

    subroutine forward_extra(label, cfg, exp_label, exp_cfg, exp_len, exp_id)
        character(len=*), intent(in), optional :: label
        type(cfg_t), intent(in), optional :: cfg
        logical, intent(in) :: exp_label, exp_cfg
        integer, intent(in) :: exp_len, exp_id
        logical :: saw_label, saw_cfg
        integer :: label_len, cfg_id
        saw_label = .not. exp_label
        saw_cfg = .not. exp_cfg
        label_len = -99
        cfg_id = -99
        !$omp parallel default(none) shared(label, cfg, saw_label, saw_cfg, label_len, cfg_id)
        !$omp single
        call extra_callee(label=label, cfg=cfg, saw_label=saw_label, saw_cfg=saw_cfg, &
            label_len=label_len, cfg_id=cfg_id)
        !$omp end single
        !$omp end parallel
        if (saw_label .neqv. exp_label) error stop 6
        if (saw_cfg .neqv. exp_cfg) error stop 7
        if (label_len /= exp_len) error stop 8
        if (cfg_id /= exp_id) error stop 9
    end subroutine

    subroutine forward_task(filter_eps, exp_eps, exp_eps_val)
        real(8), intent(in), optional :: filter_eps
        logical, intent(in) :: exp_eps
        real(8), intent(in) :: exp_eps_val
        logical :: saw_eps, saw_arr
        real(8) :: eps_val, arr_sum
        saw_eps = .not. exp_eps
        eps_val = -1.0d0
        !$omp parallel shared(filter_eps, saw_eps, saw_arr, eps_val, arr_sum)
        !$omp single
        !$omp task shared(filter_eps, saw_eps, saw_arr, eps_val, arr_sum)
        call sub_callee(eps=filter_eps, saw_eps=saw_eps, saw_arr=saw_arr, &
            eps_val=eps_val, arr_sum=arr_sum)
        !$omp end task
        !$omp taskwait
        !$omp end single
        !$omp end parallel
        if (saw_eps .neqv. exp_eps) error stop 10
        if (saw_arr) error stop 11
        if (abs(eps_val - exp_eps_val) > 1.0d-12) error stop 12
    end subroutine
end module

program openmp_optional_forward_01
    use openmp_optional_forward_01_callee, only: cfg_t
    use openmp_optional_forward_01_caller
    implicit none
    real(8), target :: v(3)
    real(8), pointer :: p(:) => null()
    real(8), allocatable :: a(:)
    type(cfg_t) :: c

    v = [1.0d0, 2.0d0, 3.0d0]
    c = cfg_t(42, 2.5d0)

    ! 1. SubroutineCall forwarding in parallel: all 4 presence combinations
    call forward_parallel(exp_eps=.false., exp_arr=.false., exp_eps_val=0.0d0, exp_arr_sum=0.0d0)
    call forward_parallel(filter_eps=1.5d0, exp_eps=.true., exp_arr=.false., exp_eps_val=1.5d0, exp_arr_sum=0.0d0)
    call forward_parallel(filter_arr=v, exp_eps=.false., exp_arr=.true., exp_eps_val=0.0d0, exp_arr_sum=6.0d0)
    call forward_parallel(filter_eps=2.5d0, filter_arr=v, exp_eps=.true., exp_arr=.true., exp_eps_val=2.5d0, exp_arr_sum=6.0d0)

    ! Disassociated pointer / unallocated allocatable passed to optional array dummy
    call forward_parallel(filter_arr=p, exp_eps=.false., exp_arr=.false., exp_eps_val=0.0d0, exp_arr_sum=0.0d0)
    call forward_parallel(filter_arr=a, exp_eps=.false., exp_arr=.false., exp_eps_val=0.0d0, exp_arr_sum=0.0d0)
    p => v
    call forward_parallel(filter_eps=0.5d0, filter_arr=p, exp_eps=.true., exp_arr=.true., exp_eps_val=0.5d0, exp_arr_sum=6.0d0)

    ! 2. FunctionCall forwarding in parallel do
    call forward_parallel_do_func(exp_total=0.0d0)
    call forward_parallel_do_func(filter_eps=1.25d0, exp_total=5.0d0)
    call forward_parallel_do_func(filter_arr=v, exp_total=24.0d0)
    call forward_parallel_do_func(filter_eps=1.25d0, filter_arr=v, exp_total=29.0d0)

    ! 3. Character and derived-type optional forwarding
    call forward_extra(exp_label=.false., exp_cfg=.false., exp_len=0, exp_id=-1)
    call forward_extra(label="hello", exp_label=.true., exp_cfg=.false., exp_len=5, exp_id=-1)
    call forward_extra(cfg=c, exp_label=.false., exp_cfg=.true., exp_len=0, exp_id=42)
    call forward_extra(label="cp2k", cfg=c, exp_label=.true., exp_cfg=.true., exp_len=4, exp_id=42)

    ! 4. Nested task forwarding
    call forward_task(exp_eps=.false., exp_eps_val=0.0d0)
    call forward_task(filter_eps=3.5d0, exp_eps=.true., exp_eps_val=3.5d0)

    print *, "ok"
end program
