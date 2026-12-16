module openmp_host_assoc_05_other
    implicit none
    integer, save :: ext_offset = 5
end module openmp_host_assoc_05_other

module openmp_host_assoc_05_mod
    use openmp_host_assoc_05_other, only: ext_offset
    implicit none

    type, private :: cfg_t
        integer :: scale
    end type cfg_t

    abstract interface
        integer function mod_fn_iface(k)
            integer, intent(in) :: k
        end function mod_fn_iface

        subroutine mod_sub_iface(k, res)
            integer, intent(in) :: k
            integer, intent(out) :: res
        end subroutine mod_sub_iface
    end interface

    integer, private, save :: mod_counter = 10
    integer, private, save :: mod_total = 0
    integer, private, parameter :: mod_weights(4) = [1, 2, 3, 4]
    integer, private, allocatable :: mod_bias(:)
    type(cfg_t), private, save :: mod_cfg = cfg_t(2)
    integer, private, save :: mod_out(4) = 0
    procedure(mod_fn_iface), pointer, private :: mod_fn_ptr => null()
    procedure(mod_sub_iface), pointer, private :: mod_sub_ptr => null()

contains

    integer function private_helper(k)
        integer, intent(in) :: k
        private_helper = k * mod_cfg%scale
    end function private_helper

    subroutine private_sub_helper(k, res)
        integer, intent(in) :: k
        integer, intent(out) :: res
        res = k * 3
    end subroutine private_sub_helper

    subroutine init_mod_state()
        if (.not. allocated(mod_bias)) allocate(mod_bias(4))
        mod_bias = [100, 200, 300, 400]
        mod_total = 0
        mod_out = 0
        mod_fn_ptr => private_helper
        mod_sub_ptr => private_sub_helper
    end subroutine init_mod_state

    ! Internal CONTAINS subroutine accessing both host variable `a` and
    ! PRIVATE, SAVE / module-scope variables and procedures.
    subroutine outer_with_host_and_mod(a)
        integer, intent(inout) :: a(4)
        integer :: i
!$omp parallel do
        do i = 1, 4
            call inner(i)
        end do
!$omp end parallel do
    contains
        subroutine inner(idx)
            integer, intent(in) :: idx
            a(idx) = mod_counter + mod_weights(idx) + mod_bias(idx) &
                   + private_helper(idx) + ext_offset
!$omp atomic
            mod_total = mod_total + idx
        end subroutine inner
    end subroutine outer_with_host_and_mod

    ! Internal CONTAINS subroutine accessing only module-scope variables
    ! (no host-frame lowering needed for the enclosing procedure).
    subroutine outer_mod_only(res)
        integer, intent(out) :: res(4)
        integer :: i
!$omp parallel do
        do i = 1, 4
            call fill_mod_out(i)
        end do
!$omp end parallel do
        res = mod_out
    contains
        subroutine fill_mod_out(idx)
            integer, intent(in) :: idx
            mod_out(idx) = mod_counter * idx + mod_cfg%scale
        end subroutine fill_mod_out
    end subroutine outer_mod_only

    ! Internal CONTAINS subroutine calling through module-scope procedure pointers
    ! (both function and subroutine procedure pointer variables).
    subroutine outer_mod_pptr(fn_res, sub_res)
        integer, intent(inout) :: fn_res(4), sub_res(4)
        integer :: i
!$omp parallel do
        do i = 1, 4
            call invoke_ptrs(i)
        end do
!$omp end parallel do
    contains
        subroutine invoke_ptrs(idx)
            integer, intent(in) :: idx
            fn_res(idx) = mod_fn_ptr(idx)
            call mod_sub_ptr(idx, sub_res(idx))
        end subroutine invoke_ptrs
    end subroutine outer_mod_pptr

    integer function get_mod_total()
        get_mod_total = mod_total
    end function get_mod_total

end module openmp_host_assoc_05_mod

program openmp_host_assoc_05
    use openmp_host_assoc_05_mod
    implicit none
    integer :: a(4), b(4), c(4), d(4), i, expected

    call init_mod_state()
    a = 0
    call outer_with_host_and_mod(a)
    do i = 1, 4
        expected = 10 + i + 100 * i + 2 * i + 5
        if (a(i) /= expected) error stop 1
    end do
    if (get_mod_total() /= 10) error stop 2

    call outer_mod_only(b)
    do i = 1, 4
        if (b(i) /= 10 * i + 2) error stop 3
    end do

    c = 0
    d = 0
    call outer_mod_pptr(c, d)
    do i = 1, 4
        if (c(i) /= 2 * i) error stop 4
        if (d(i) /= 3 * i) error stop 5
    end do
end program openmp_host_assoc_05
