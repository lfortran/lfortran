! A generic binding of a type declared in a module procedure, or in one of
! its internal procedures, whose specific binding names a module procedure
! that the module defines later (#14845).
module derived_types_266_m
    implicit none
contains
    integer function in_module_procedure()
        type :: t
        contains
            procedure, nopass :: get
            procedure, nopass :: first
            generic :: g => get
            generic :: h => first, twice
            procedure, nopass :: twice
        end type
        type(t) :: x
        in_module_procedure = x%g() + x%h() + x%h(5)
    end function

    integer function first()
        first = 1
    end function

    integer function in_internal_procedure()
        in_internal_procedure = inner()
    contains
        integer function inner()
            type :: u
            contains
                procedure, nopass :: get
                generic :: g => get
            end type
            type(u) :: y
            inner = y%g()
        end function
    end function

    integer function get()
        get = 3
    end function

    integer function twice(i)
        integer, intent(in) :: i
        twice = 2*i
    end function
end module

program derived_types_266
    use derived_types_266_m, only: in_module_procedure, in_internal_procedure
    implicit none
    if (in_module_procedure() /= 14) error stop
    if (in_internal_procedure() /= 3) error stop
    print *, in_module_procedure(), in_internal_procedure()
end program
