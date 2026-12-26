module bindc_generic_same_name_01_mod
! A BIND(C) procedure without NAME= that shares the name of its generic
! interface: its binding label is the plain name.
use, intrinsic :: iso_c_binding, only: c_int
implicit none

! Interface body of a C function
interface bgsn_triple
    integer(c_int) function bgsn_triple(n) bind(c)
        import :: c_int
        integer(c_int), value :: n
    end function
end interface

! A definition that C calls
interface bgsn_area
    procedure :: bgsn_area, area_real
end interface

contains

    integer(c_int) function bgsn_area(n) bind(c)
        integer(c_int), value :: n
        bgsn_area = n * n
    end function

    real function area_real(x)
        real, intent(in) :: x
        area_real = x * x
    end function

end module

program bindc_generic_same_name_01
use bindc_generic_same_name_01_mod
implicit none
interface
    integer(c_int) function bgsn_area_plus_one(n) bind(c)
        import :: c_int
        integer(c_int), value :: n
    end function
end interface
integer(c_int) :: i

if (bgsn_triple(4_c_int) /= 12) error stop
if (bgsn_area(3_c_int) /= 9) error stop
if (abs(bgsn_area(1.5) - 2.25) > 1e-6) error stop
if (bgsn_area_plus_one(5_c_int) /= 26) error stop
i = 1
call increase(i)
if (i /= 11) error stop
print *, "ok"

contains

    ! The same with a subroutine and a generic in an internal procedure
    subroutine increase(k)
        integer(c_int), intent(inout) :: k
        interface bgsn_add_ten
            subroutine bgsn_add_ten(n) bind(c)
                import :: c_int
                integer(c_int), intent(inout) :: n
            end subroutine
        end interface
        call bgsn_add_ten(k)
    end subroutine

end program
