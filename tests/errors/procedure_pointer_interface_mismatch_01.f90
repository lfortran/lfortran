! Procedure pointer assignment (F2018 10.2.2.4): when the pointer has an
! explicit interface, its characteristics must match the target, and a pure
! procedure pointer requires a pure target (while an impure procedure pointer
! may point to a pure target, and null() is always allowed).
subroutine pure_mismatch()
    implicit none
    abstract interface
        pure integer function pure_fn(x)
            integer, intent(in) :: x
        end function
        integer function impure_fn(x)
            integer, intent(in) :: x
        end function
    end interface
    procedure(pure_fn), pointer :: pp
    procedure(impure_fn), pointer :: ip
    pp => pure_f     ! valid
    pp => null()     ! valid
    ip => pure_f     ! valid: pure target for impure pointer
    pp => impure_f   ! {Error} a pure procedure pointer requires a pure target
contains
    pure integer function pure_f(x)
        integer, intent(in) :: x
        pure_f = x + 1
    end function
    integer function impure_f(x)
        integer, intent(in) :: x
        print *, x
        impure_f = x + 1
    end function
end subroutine

subroutine intent_mismatch()
    implicit none
    abstract interface
        subroutine sub_in(x)
            integer, intent(in) :: x
        end subroutine
    end interface
    procedure(sub_in), pointer :: p
    p => sub_out     ! {Error} intent mismatch
contains
    subroutine sub_out(x)
        integer, intent(out) :: x
        x = 1
    end subroutine
end subroutine

subroutine optional_mismatch()
    implicit none
    abstract interface
        subroutine sub_req(x)
            integer, intent(in) :: x
        end subroutine
    end interface
    procedure(sub_req), pointer :: p
    p => sub_opt     ! {Error} OPTIONAL mismatch
contains
    subroutine sub_opt(x)
        integer, intent(in), optional :: x
    end subroutine
end subroutine

subroutine value_mismatch()
    implicit none
    abstract interface
        subroutine sub_ref(x)
            integer, intent(in) :: x
        end subroutine
    end interface
    procedure(sub_ref), pointer :: p
    p => sub_val     ! {Error} VALUE mismatch
contains
    subroutine sub_val(x)
        integer, intent(in), value :: x
    end subroutine
end subroutine
