module procedure_pointer_56_mod
    implicit none
    abstract interface
        real function unary_real_f(x)
            real, intent(in) :: x
        end function
    end interface
    procedure(unary_real_f), pointer :: abs => null()
contains
    real function add_one(x)
        real, intent(in) :: x
        add_one = x + 1.0
    end function

    real function negate(x)
        real, intent(in) :: x
        negate = -x
    end function
end module

program procedure_pointer_56
    use iso_c_binding, only: c_float, c_funloc, c_f_procpointer
    use procedure_pointer_56_mod, only: unary_real_f, abs, add_one, negate
    implicit none

    abstract interface
        real(c_float) function c_unary_f(x) bind(C)
            import :: c_float
            real(c_float), value :: x
        end function

        subroutine unary_sub(x)
            real, intent(out) :: x
        end subroutine
    end interface

    type :: holder_t
        procedure(unary_real_f), pointer, nopass :: ccos => null()
        procedure(unary_real_f), pointer, nopass :: sin => null()
    end type

    procedure(unary_real_f), pointer :: ccos
    procedure(unary_real_f), pointer :: sin
    procedure(unary_real_f), pointer :: cos
    procedure(unary_sub), pointer :: cpu_time
    procedure(c_unary_f), pointer :: cexp
    type(holder_t) :: h
    real :: val

    ! Local procedure pointers shadowing specific and generic intrinsic functions
    ccos => my_cos
    sin => my_double
    cos => add_one
    if (error_too_large(ccos(0.0), 1.0)) error stop 1
    if (error_too_large(sin(3.0), 6.0)) error stop 2
    if (error_too_large(cos(4.0), 5.0)) error stop 3

    ! Local procedure pointer shadowing an intrinsic subroutine
    cpu_time => set_42
    val = 0.0
    call cpu_time(val)
    if (error_too_large(val, 42.0)) error stop 4

    ! Module procedure pointer shadowing an intrinsic function
    abs => negate
    if (error_too_large(abs(5.0), -5.0)) error stop 5

    ! Derived-type procedure pointer components shadowing intrinsic functions
    h%ccos => my_cos
    h%sin => my_double
    if (error_too_large(h%ccos(0.0), 1.0)) error stop 6
    if (error_too_large(h%sin(2.5), 5.0)) error stop 7

    ! bind(C) procedure pointer via c_f_procpointer shadowing an intrinsic
    call c_f_procpointer(c_funloc(c_triple), cexp)
    if (error_too_large(real(cexp(3.0_c_float)), 9.0)) error stop 8

    ! Host-associated procedure pointer shadowing an intrinsic
    call check_host_associated()

    print *, "OK"
contains
    logical function error_too_large(a, b)
        real, intent(in) :: a, b
        error_too_large = (a - b > 1e-5) .or. (b - a > 1e-5)
    end function

    real function my_cos(x)
        real, intent(in) :: x
        my_cos = 1.0 - 0.5 * x * x
    end function

    real function my_double(x)
        real, intent(in) :: x
        my_double = 2.0 * x
    end function

    subroutine set_42(x)
        real, intent(out) :: x
        x = 42.0
    end subroutine

    real(c_float) function c_triple(x) bind(C)
        real(c_float), value :: x
        c_triple = 3.0_c_float * x
    end function

    subroutine check_host_associated()
        if (error_too_large(ccos(0.0), 1.0)) error stop 9
        if (error_too_large(sin(4.0), 8.0)) error stop 10
    end subroutine
end program
