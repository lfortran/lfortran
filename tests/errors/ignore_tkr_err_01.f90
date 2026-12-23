module ignore_tkr_err_mod
    use iso_c_binding
    implicit none

    ! 1. Non-procedure scope: module
    !dir$ ignore_tkr a
    integer :: mod_var

    ! 2. Non-procedure scope: derived type
    type :: bad_type
        !dir$ ignore_tkr x
        integer :: x
    end type bad_type

    ! 3. Ambiguous generic interface with ignore_tkr / no_arg_check
    interface ambig_gen
        module procedure ambig_a
        module procedure ambig_b
    end interface ambig_gen

    ! 3b. bind(C) assumed-length character descriptor dummies cannot ignore T/K/R
    interface
        subroutine bad_bindc_char_scalar(s) bind(C)
            import :: c_char
            character(len=*), intent(in) :: s
            !dir$ ignore_tkr (t) s
        end subroutine bad_bindc_char_scalar

        subroutine bad_bindc_char_arr(sa) bind(C)
            import :: c_char
            character(len=*), intent(in) :: sa(*)
            !GCC$ attributes no_arg_check :: sa
        end subroutine bad_bindc_char_arr
    end interface

contains

    subroutine ambig_a(x)
        real, intent(in) :: x(*)
        !GCC$ attributes no_arg_check :: x
    end subroutine ambig_a

    subroutine ambig_b(x)
        integer, intent(in) :: x
    end subroutine ambig_b

    ! 4. Invalid dummy constraints
    subroutine bad_value_dummy(x)
        integer, value :: x
        !GCC$ attributes no_arg_check :: x
    end subroutine bad_value_dummy

    subroutine bad_non_dummy(x)
        integer :: x, local_y
        !GCC$ attributes no_arg_check :: local_y
        local_y = x
    end subroutine bad_non_dummy

    subroutine bad_assumed_shape_rank(a)
        real :: a(:)
        !dir$ ignore_tkr (r) a
    end subroutine bad_assumed_shape_rank

    subroutine bad_assumed_rank_rank(a)
        real :: a(..)
        !GCC$ attributes no_arg_check :: a
    end subroutine bad_assumed_rank_rank

    subroutine bad_allocatable(a)
        real, allocatable :: a(:)
        !dir$ ignore_tkr (t) a
    end subroutine bad_allocatable

    subroutine bad_pointer(a)
        real, pointer :: a(:)
        !dir$ ignore_tkr (k) a
    end subroutine bad_pointer

    subroutine bad_proc_dummy(p)
        procedure(sub_k_scalar) :: p
        !dir$ ignore_tkr p
    end subroutine bad_proc_dummy

    ! 5. Malformed directives
    subroutine bad_syntax(a)
        real :: a(*)
        !GCC$ attributes no_arg_check a
        !GCC$ attributes no_arg_check ::
        !dir$ ignore_tkr (t a
        !dir$ ignore_tkr (q) a
        !dir$ ignore_tkr () a
        !dir$ ignore_tkr a,
    end subroutine bad_syntax

    subroutine bad_unsupported_p(a)
        real :: a(*)
        !dir$ ignore_tkr (p) not_a_dummy
        !dir$ ignore_tkr (p) a
    end subroutine bad_unsupported_p

    ! 6. Directive after executable statement in a subroutine
    subroutine bad_after_exec(a)
        real :: a(*)
        a(1) = 1.0
        !dir$ ignore_tkr a
    end subroutine bad_after_exec

    ! 7. Helpers for selective call-site errors
    subroutine sub_k_scalar(x)
        real(4), intent(in) :: x
        !dir$ ignore_tkr (k) x
    end subroutine sub_k_scalar

    subroutine sub_k_arr10(a)
        real(4), intent(in) :: a(10)
        !dir$ ignore_tkr (k) a
    end subroutine sub_k_arr10

    subroutine sub_k_shape2d(a)
        real(4), intent(in) :: a(:,:)
        !dir$ ignore_tkr (k) a
    end subroutine sub_k_shape2d

    subroutine sub_rk_real(a)
        real(4), intent(in) :: a(*)
        !dir$ ignore_tkr (rk) a
    end subroutine sub_rk_real

    subroutine sub_d_scalar(x)
        real(8), intent(in) :: x
        !dir$ ignore_tkr (d) x
    end subroutine sub_d_scalar

end module ignore_tkr_err_mod

submodule (ignore_tkr_err_mod) ignore_tkr_err_submod
    ! 8. Non-procedure scope: submodule
    !dir$ ignore_tkr a
end submodule ignore_tkr_err_submod

block data ignore_tkr_err_bd
    ! 9. Non-procedure scope: block data
    !dir$ ignore_tkr a
end block data ignore_tkr_err_bd

program ignore_tkr_err_01
    use ignore_tkr_err_mod
    implicit none

    ! 10. Non-procedure scope: program
    !dir$ ignore_tkr r8

    real(8) :: r8, d3(3), d1(4)
    integer(4) :: i4
    class(*), allocatable :: poly

    ! 11. Non-procedure scope: block
    block
        !dir$ ignore_tkr r8
        integer :: blk_x
        blk_x = 1
    end block

    ! 12. Selective call-site errors for (k), (rk), and (d)
    call sub_k_scalar(i4)       ! type mismatch
    call sub_k_scalar(d3)       ! array-to-scalar
    call sub_k_arr10(r8)        ! scalar-to-array
    call sub_k_shape2d(d1)      ! 1D-to-2D assumed-shape
    call sub_k_arr10(d3)        ! explicit-shape too small (3 < 10)
    call sub_k_scalar(poly)     ! class(*) to (k)
    call sub_rk_real(i4)        ! (rk) rejecting type mismatch
    call sub_d_scalar(d3)       ! (d) is device-only, must reject array-to-scalar
end program ignore_tkr_err_01
