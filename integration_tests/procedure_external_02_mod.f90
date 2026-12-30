module procedure_external_02_mod
use iso_c_binding, only: c_int
implicit none
abstract interface
    integer(c_int) function c_iface(i) bind(c)
    import :: c_int
    integer(c_int), value :: i
    end function
    real function iface(x)
    real, intent(in) :: x
    end function
end interface
procedure() :: scale_it
procedure(real) :: triple
procedure(iface) :: explicit_triple
procedure(c_iface), bind(c, name="procedure_external_02_c") :: from_c
contains
real function call_triple(x)
real, intent(in) :: x
call_triple = triple(x)
end function
end module
