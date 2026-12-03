! Generic bindings of derived types declared in procedures (#14845).
! GFortran 15 rejects both cases: a generic binding of a type declared in
! a procedure whose specific binding names a procedure already defined or
! use associated (it reports that the procedure "must be a module procedure
! or an external procedure with an explicit interface", or that the generic
! "should be a FUNCTION").
module derived_types_268_m
    implicit none
    type :: b
        integer :: i = 0
    contains
        procedure :: plus
    end type
contains
    integer function early()
        early = 1
    end function

    integer function plus(x, y)
        class(b), intent(in) :: x, y
        plus = x%i + y%i
    end function

    ! One generic mixes a specific naming an earlier module procedure and
    ! one naming a later module procedure. Another type has no specific
    ! naming a later procedure, and an extension of a module type has an
    ! operator naming an inherited specific.
    integer function mixed()
        type :: t
        contains
            procedure, nopass :: early
            procedure, nopass :: late
            generic :: g => early, late
        end type
        type :: u
        contains
            procedure, nopass :: early
            generic :: h => early
        end type
        type, extends(b) :: v
        contains
            generic :: operator(+) => plus
        end type
        type(t) :: x
        type(u) :: y
        type(v) :: p, q
        p%i = 10
        q%i = 20
        mixed = x%g() + x%g(5) + y%h() + (p + q)
    end function

    integer function late(i)
        integer, intent(in) :: i
        late = 2*i
    end function
end module

module derived_types_268_procs
    implicit none
contains
    integer function one()
        one = 1
    end function

    integer function add(i)
        integer, intent(in) :: i
        add = i + 1
    end function
end module

program derived_types_268
    use derived_types_268_m, only: mixed
    use derived_types_268_procs, only: one, add
    implicit none
    type :: p
    contains
        procedure, nopass :: one
        generic :: g => one
    end type
    if (mixed() /= 1 + 10 + 1 + 30) error stop
    if (extended_generic() /= 1 + 41) error stop
    print *, mixed(), extended_generic()
contains
    ! A generic extending the generic of a main-program type.
    integer function extended_generic()
        type, extends(p) :: c
        contains
            procedure, nopass :: add
            generic :: g => add
        end type
        type(c) :: a
        extended_generic = a%g() + a%g(40)
    end function
end program
