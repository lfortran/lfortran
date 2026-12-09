module kind_array_element_01_mod
    use iso_fortran_env, only: real_kinds
    implicit none
    integer, parameter :: rk(2) = [4, 8]
    integer, parameter :: ik(2) = [4, 8]

    real(rk(2)) :: mv = 1.5_8

    type :: t
        real(kind=rk(2)) :: c
        integer(ik(2)) :: n
    end type t

contains

    real(rk(2)) function twice(x)
        real(rk(2)), intent(in) :: x
        twice = 2 * x
    end function twice

    integer function ext_precision(y)
        real(real_kinds(3)), intent(in) :: y
        ext_precision = precision(y)
    end function ext_precision

end module kind_array_element_01_mod

program kind_array_element_01
    use iso_fortran_env, only: real_kinds
    use kind_array_element_01_mod
    implicit none
    real(real_kinds(3)) :: x
    real(kind=real_kinds(2)) :: d
    integer(ik(2)) :: i
    complex(rk(2)) :: z
    real(rk(1) * 2) :: w
    type(t) :: v

    x = 1
    if (kind(x) /= real_kinds(3)) error stop
    if (precision(x) /= precision(real(0, real_kinds(3)))) error stop
    if (precision(x) <= precision(1.0d0)) error stop
    if (ext_precision(x) /= precision(x)) error stop
    print *, precision(x)

    if (kind(d) /= real_kinds(2)) error stop
    if (kind(i) /= 8) error stop
    if (kind(z) /= 8) error stop
    if (kind(w) /= 8) error stop
    if (kind(mv) /= 8) error stop
    if (kind(v%c) /= 8) error stop
    if (kind(v%n) /= 8) error stop

    i = huge(0_8)
    if (i /= huge(0_8)) error stop
    z = (1.0_8, 2.0_8)
    if (abs(aimag(z) - 2.0_8) > 1.0e-12_8) error stop
    v%c = twice(mv)
    if (abs(v%c - 3.0_8) > 1.0e-12_8) error stop
end program kind_array_element_01
