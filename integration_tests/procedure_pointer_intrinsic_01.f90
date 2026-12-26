! Specific intrinsic functions as targets of procedure pointers, without the
! INTRINSIC attribute, and as actual arguments
module procedure_pointer_intrinsic_01_mod
    implicit none
    abstract interface
        pure function f8(x) result(r)
            double precision, intent(in) :: x
            double precision :: r
        end function
        real function g4(x, y)
            real, intent(in) :: x, y
        end function
        double precision function g8(x, y)
            double precision, intent(in) :: x, y
        end function
        integer function i8(x)
            double precision, intent(in) :: x
        end function
        real function c4(x)
            complex, intent(in) :: x
        end function
    end interface
    type :: t
        procedure(f8), pointer, nopass :: p => null()
    end type
contains
    subroutine select_function(k, p)
        integer, intent(in) :: k
        procedure(f8), pointer, intent(out) :: p
        if (k == 1) then
            p => dcos
        else
            p => dsin
        end if
    end subroutine

    double precision function apply(f, x, y)
        procedure(g8) :: f
        double precision, intent(in) :: x, y
        apply = f(x, y)
    end function
end module

program procedure_pointer_intrinsic_01
    use procedure_pointer_intrinsic_01_mod
    implicit none
    intrinsic :: dsign, dtanh
    type(t) :: x
    procedure(f8), pointer :: p8
    procedure(g4), pointer :: p4
    procedure(g8), pointer :: q8
    procedure(i8), pointer :: pi
    procedure(c4), pointer :: pc

    call select_function(1, p8)
    if (abs(p8(0.5d0) - 0.87758256189037276d0) > 1d-14) error stop 1
    call select_function(2, p8)
    if (abs(p8(0.5d0) - 0.47942553860420301d0) > 1d-14) error stop 2
    x%p => dexp
    if (abs(x%p(1d0) - 2.7182818284590451d0) > 1d-14) error stop 3
    p4 => atan2
    if (abs(p4(1.0, 2.0) - 0.463647604) > 1e-6) error stop 4
    p4 => mod_real
    if (abs(p4(7.0, 4.0) - 3.0) > 1e-6) error stop 5
    p4 => amod
    if (abs(p4(7.0, 5.0) - 2.0) > 1e-6) error stop 6
    q8 => dmod
    if (abs(q8(7d0, 4d0) - 3d0) > 1d-14) error stop 7
    pi => idnint
    if (pi(2.7d0) /= 3) error stop 8
    block
        pc => cabs
    end block
    if (abs(pc((3.0, 4.0)) - 5.0) > 1e-6) error stop 9
    ! The generic function remains available
    if (abs(generic() - 0.46364760900080609d0) > 1d-14) error stop 10

    ! With the INTRINSIC attribute
    p8 => dtanh
    if (abs(p8(1d0) - 0.76159415595576485d0) > 1d-14) error stop 11
    if (abs(apply(dsign, 2d0, -1d0) + 2d0) > 1d-14) error stop 12
contains
    double precision function generic()
        intrinsic :: atan2
        procedure(g4), pointer :: p
        p => atan2
        generic = atan2(1d0, 2d0) + (p(1.0, 2.0) - atan2(1.0, 2.0))
    end function

    real function mod_real(x, y)
        real, intent(in) :: x, y
        mod_real = mod(x, y)
    end function
end program
