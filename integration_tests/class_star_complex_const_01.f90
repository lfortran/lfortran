program class_star_complex_const_01
    use iso_fortran_env, only: real64
    implicit none

    class(*), allocatable :: x, x8, x_expr, x_int, x_var
    class(*), pointer :: p
    complex :: z, z_var
    complex(real64) :: z8
    real :: a, b
    integer :: n

    ! Single-precision complex constant source into allocatable class(*)
    allocate(x, source=(4.0, 5.0))
    select type (x)
    type is (complex)
        z = x
    class default
        error stop 1
    end select
    if (abs(real(z) - 4.0) > 1e-6 .or. abs(aimag(z) - 5.0) > 1e-6) error stop 2

    ! Single-precision complex constant source into pointer class(*)
    allocate(p, source=(4.0, 5.0))
    select type (p)
    type is (complex)
        z = p
    class default
        error stop 3
    end select
    if (abs(real(z) - 4.0) > 1e-6 .or. abs(aimag(z) - 5.0) > 1e-6) error stop 4
    deallocate(p)

    ! Double-precision complex constant source
    allocate(x8, source=(1.5_real64, -2.5_real64))
    select type (x8)
    type is (complex(real64))
        z8 = x8
    class default
        error stop 5
    end select
    if (abs(real(z8, real64) - 1.5_real64) > 1e-12_real64 .or. &
        abs(aimag(z8) + 2.5_real64) > 1e-12_real64) error stop 6

    ! Non-constant scalar complex expression source
    a = 2.0
    b = 3.0
    allocate(x_expr, source=cmplx(a, b))
    select type (x_expr)
    type is (complex)
        z = x_expr
    class default
        error stop 7
    end select
    if (abs(real(z) - 2.0) > 1e-6 .or. abs(aimag(z) - 3.0) > 1e-6) error stop 8

    ! Non-constant scalar integer expression source
    n = 3
    allocate(x_int, source=n + 1)
    select type (x_int)
    type is (integer)
        if (x_int /= 4) error stop 9
    class default
        error stop 10
    end select

    ! Scalar complex variable source
    z_var = (7.0, 8.0)
    allocate(x_var, source=z_var)
    select type (x_var)
    type is (complex)
        z = x_var
    class default
        error stop 11
    end select
    if (abs(real(z) - 7.0) > 1e-6 .or. abs(aimag(z) - 8.0) > 1e-6) error stop 12

    print *, "ok"
end program class_star_complex_const_01
