module modfile_struct_const_array_01_m2
    ! Constants of derived types declared in other modules, used in the
    ! executable statements of module procedures. Their compile time values
    ! are stored in this module's file, which must name each type with a
    ! symbol this module owns.
    use modfile_struct_const_array_01_m1
    use, intrinsic :: ieee_exceptions, only: ieee_flag_type, ieee_invalid, &
        ieee_overflow, ieee_get_flag, ieee_set_flag
    implicit none
contains
    subroutine from_constructor(c)
        integer, intent(out) :: c(2)
        type(flag) :: a(2)
        a = [overflow, underflow]
        c = a%value
    end subroutine

    subroutine from_scalar(c)
        integer, intent(out) :: c(2)
        type(flag) :: a(2)
        a = underflow
        c = a%value
    end subroutine

    subroutine from_section(c)
        integer, intent(out) :: c(2)
        type(flag) :: a(2)
        a = all_flags(3:2:-1)
        c = a%value
    end subroutine

    subroutine from_reshape(c)
        integer, intent(out) :: c(2)
        type(flag) :: a(2, 1)
        a = reshape([underflow, overflow], [2, 1])
        c = a(:, 1)%value
    end subroutine

    subroutine from_argument(c)
        integer, intent(out) :: c(2)
        c(1) = total([overflow, underflow])
        c(2) = size([overflow, underflow, overflow])
    end subroutine

    integer function total(a)
        type(flag), intent(in) :: a(:)
        total = sum(a%value)
    end function

    subroutine from_intrinsic_module(n_clear)
        integer, intent(out) :: n_clear
        type(ieee_flag_type) :: flags(2)
        logical :: values(2)
        flags = [ieee_invalid, ieee_overflow]
        values = .true.
        call ieee_set_flag(flags, .false.)
        call ieee_get_flag(flags, values)
        n_clear = count(.not. values)
    end subroutine

    subroutine from_spec_expr_local(k, n, m)
        integer, intent(in) :: k
        integer, intent(out) :: n, m
        integer :: a(k + size([overflow, underflow]))
        character(len=k + size([overflow, underflow])) :: ch
        a = 1
        ch = "a"
        n = size(a)
        m = len(ch)
    end subroutine

    subroutine from_spec_expr_dummy(k, a)
        integer, intent(in) :: k
        integer, intent(out) :: a(k + size([overflow, underflow]))
        a = 7
    end subroutine
end module
