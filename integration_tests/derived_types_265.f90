module derived_types_265_a
    implicit none
contains
    integer function get()
        get = 3
    end function
end module

module derived_types_265_m
    use derived_types_265_a, only: get
    implicit none
contains
    integer function in_module_procedure()
        type :: t
        contains
            procedure, nopass :: get
            generic :: g => get
        end type
        type(t) :: x
        in_module_procedure = x%g()
    end function
end module

! A generic binding of a derived type declared in a main program, in an
! internal procedure or in a module procedure (#14845).
program derived_types_265
    use derived_types_265_a, only: get
    use derived_types_265_m, only: in_module_procedure
    implicit none
    interface
        subroutine derived_types_265_add(x, y)
            integer, intent(inout) :: x
            integer, intent(in) :: y
        end subroutine
    end interface
    type :: t
    contains
        procedure, nopass :: get
        procedure, nopass :: add => derived_types_265_add
        generic :: g => get
        generic :: add_g => add
    end type
    type(t) :: x
    integer :: s
    if (x%g() /= 3) error stop
    s = 1
    call x%add(s, 2)
    call x%add_g(s, 3)
    if (s /= 6) error stop
    if (in_internal_function() /= 3) error stop
    if (in_module_procedure() /= 3) error stop
    print *, x%g(), s, in_internal_function(), in_module_procedure()
contains
    integer function in_internal_function()
        type :: u
        contains
            procedure, nopass :: get
            generic :: g => get
        end type
        type(u) :: y
        in_internal_function = y%g()
    end function
end program

subroutine derived_types_265_add(x, y)
    integer, intent(inout) :: x
    integer, intent(in) :: y
    x = x + y
end subroutine
