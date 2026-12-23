module separate_compilation_procedure_pointer_03a_mod
    use, intrinsic :: iso_c_binding, only: c_funptr, c_f_procpointer, c_float
    implicit none
    private

    abstract interface
        subroutine g(x, r)
            real, intent(in) :: x
            complex, intent(out) :: r
        end subroutine
        subroutine iface_before(x, r)
            real, intent(in) :: x
            complex, intent(out) :: r
        end subroutine
    end interface

    type, public :: func_holder
        procedure(f), pointer, nopass :: f => null()
        procedure(g), pointer, nopass :: g => null()
        procedure(iface_after), pointer, nopass :: fp_after => null()
        procedure(iface_before), pointer, nopass :: fp_before => null()
        procedure(fc), pointer, nopass :: fc => null()
    contains
        procedure :: init_cptr
        procedure :: eval_f
        procedure :: eval_fc
    end type

    abstract interface
        subroutine f(x, r)
            real, intent(in) :: x
            complex, intent(out) :: r
        end subroutine
        subroutine iface_after(x, r)
            real, intent(in) :: x
            complex, intent(out) :: r
        end subroutine
        subroutine fc(x, r) bind(c)
            import :: c_float
            real(c_float), intent(in) :: x
            complex(c_float), intent(out) :: r
        end subroutine
    end interface

contains

    subroutine init_cptr(this, fn)
        class(func_holder), intent(inout) :: this
        type(c_funptr), intent(in) :: fn
        call c_f_procpointer(fn, this%fc)
    end subroutine

    function eval_f(this, x) result(r)
        class(func_holder), intent(in) :: this
        real, intent(in) :: x
        complex :: r
        call this%f(x, r)
    end function

    function eval_fc(this, x) result(r)
        class(func_holder), intent(in) :: this
        real(c_float), intent(in) :: x
        complex(c_float) :: r
        call this%fc(x, r)
    end function

end module separate_compilation_procedure_pointer_03a_mod
