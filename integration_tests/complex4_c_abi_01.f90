! complex(4) values passed to and returned from C functions by value keep
! their imaginary part: the runtime's exp, sin and sqrt and a bind(c)
! function follow the C ABI of the target (on AArch64 the real and imaginary
! parts are passed in two registers) (#20817)
module complex4_c_abi_01_mod
    use iso_c_binding, only: c_float_complex
    implicit none
contains
    function c4_scale(x) bind(c, name="complex4_c_abi_01_scale") result(r)
        complex(c_float_complex), value :: x
        complex(c_float_complex) :: r
        r = cmplx(2 * real(x), 3 * aimag(x), c_float_complex)
    end function
end module

program complex4_c_abi_01
    use complex4_c_abi_01_mod, only: c_float_complex
    implicit none
    interface
        function c_scale(x) bind(c, name="complex4_c_abi_01_scale") result(r)
            import :: c_float_complex
            complex(c_float_complex), value :: x
            complex(c_float_complex) :: r
        end function
    end interface
    complex(4) :: z, w
    real(4) :: a, b
    a = 0.5
    b = 0.25
    z = cmplx(a, b, 4)

    w = exp(z)
    print *, w
    call check(w, 1.5974665, 0.4079002)
    w = sin(z)
    print *, w
    call check(w, 0.4944858, 0.2216882)
    w = sqrt(z)
    print *, w
    call check(w, 0.7276734, 0.1717809)
    w = c_scale(z)
    print *, w
    call check(w, 1.0, 0.75)

contains

    subroutine check(x, re, im)
        complex(4), intent(in) :: x
        real(4), intent(in) :: re, im
        if (abs(real(x) - re) > 1.0e-5) error stop
        if (abs(aimag(x) - im) > 1.0e-5) error stop
    end subroutine
end program
