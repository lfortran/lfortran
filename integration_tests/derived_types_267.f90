! A derived type declared in a procedure extends a type of the enclosing
! module, module procedure or main program, and its generic bindings name
! inherited specific bindings or extend the parent's generic binding
! (#14845). The parent's bindings are added only once its scope is
! complete, after the procedure.
module derived_types_267_m
    implicit none
    type :: p
    contains
        procedure, nopass :: get
    end type
    type :: q
    contains
        procedure, nopass :: one
        generic :: g => one
    end type
contains
    integer function get()
        get = 5
    end function

    integer function one()
        one = 1
    end function

    ! A generic naming a specific inherited from a module type.
    integer function inherited_specific()
        type, extends(p) :: c
        contains
            generic :: g => get
        end type
        type(c) :: a
        inherited_specific = a%g()
    end function

    ! A generic extending the generic of a module type, and one of its
    ! extensions in an internal procedure extending it again.
    integer function extended_generic()
        type, extends(q) :: r
        contains
            procedure, nopass :: add
            generic :: g => add
        end type
        type(r) :: a
        extended_generic = a%g() + a%g(10) + inner()
    contains
        integer function inner()
            type, extends(r) :: s
            contains
                procedure, nopass :: add3
                generic :: g => add3
            end type
            type(s) :: b
            inner = b%g() + b%g(20) + b%g(100, 200, 300)
        end function
    end function

    integer function add(i)
        integer, intent(in) :: i
        add = i + 1
    end function

    integer function add3(i, j, k)
        integer, intent(in) :: i, j, k
        add3 = i + j + k
    end function
end module

module derived_types_267_procs
    implicit none
contains
    integer function two()
        two = 2
    end function
end module

program derived_types_267
    use derived_types_267_m, only: inherited_specific, extended_generic
    use derived_types_267_procs, only: two
    implicit none
    type :: t
    contains
        procedure, nopass :: two
    end type
    if (inherited_specific() /= 5) error stop
    if (extended_generic() /= 1 + 11 + (1 + 21 + 600)) error stop
    if (program_parent() /= 2) error stop
    print *, inherited_specific(), extended_generic(), program_parent()
contains
    ! A generic naming a specific inherited from a main-program type.
    integer function program_parent()
        type, extends(t) :: u
        contains
            generic :: g => two
        end type
        type(u) :: a
        program_parent = a%g()
    end function
end program
