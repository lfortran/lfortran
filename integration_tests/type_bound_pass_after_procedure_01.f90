! PASS(name) where a dummy procedure comes before the passed-object argument:
! declared by an interface body, EXTERNAL or PROCEDURE; also with two dummy
! procedures, in a subroutine, for a deferred binding and an override (#21733).
module type_bound_pass_after_procedure_01_m
    implicit none

    type, abstract :: shape
        real :: side = 3
    contains
        procedure(visit_any), pass(self), deferred :: visit
        procedure, pass(self) :: map
        procedure, pass(self) :: compose
        procedure, pass(self) :: map_external
    end type

    type, extends(shape) :: square
    contains
        procedure, pass(self) :: visit => visit_square
    end type

    ! A procedure pointer component
    type :: holder
        real :: weight = 7
        procedure(weigh), pointer, pass(self) :: p => null()
    end type

    abstract interface
        subroutine visit_any(action, self)
            import :: shape
            interface
                subroutine action(v)
                    real, intent(in) :: v
                end subroutine
            end interface
            class(shape), intent(in) :: self
        end subroutine
    end interface

    real :: seen = 0

contains

    real function map(f, self)
        interface
            real function f(v)
                real, intent(in) :: v
            end function
        end interface
        class(shape), intent(in) :: self
        map = f(self%side)
    end function

    real function compose(f, g, self, shift)
        interface
            real function f(v)
                real, intent(in) :: v
            end function
        end interface
        procedure(double) :: g
        class(shape), intent(in) :: self
        real, intent(in) :: shift
        compose = f(g(self%side)) + shift
    end function

    subroutine map_external(f, self, r)
        real, external :: f
        class(shape), intent(in) :: self
        real, intent(out) :: r
        r = f(self%side)
    end subroutine

    subroutine visit_square(action, self)
        interface
            subroutine action(v)
                real, intent(in) :: v
            end subroutine
        end interface
        class(square), intent(in) :: self
        call action(4*self%side)
    end subroutine

    real function weigh(f, self)
        interface
            real function f(v)
                real, intent(in) :: v
            end function
        end interface
        class(holder), intent(in) :: self
        weigh = f(self%weight)
    end function

    real function double(v)
        real, intent(in) :: v
        double = 2*v
    end function

    real function negate(v)
        real, intent(in) :: v
        negate = -v
    end function

    subroutine record(v)
        real, intent(in) :: v
        seen = v
    end subroutine

end module

program type_bound_pass_after_procedure_01
    use type_bound_pass_after_procedure_01_m
    implicit none
    type(square) :: s
    class(shape), allocatable :: p
    type(holder) :: h
    real :: r

    if (s%map(double) /= 6) error stop 1
    if (s%compose(negate, double, 1.0) /= -5) error stop 2
    call s%map_external(negate, r)
    if (r /= -3) error stop 3
    call s%visit(record)
    if (seen /= 12) error stop 4

    allocate(square :: p)
    p%side = 5
    if (p%map(f=negate) /= -5) error stop 5
    if (p%compose(shift=1.0, g=negate, f=double) /= -9) error stop 6
    call p%visit(record)
    if (seen /= 20) error stop 7

    h%p => weigh
    if (h%p(double) /= 14) error stop 8
    print *, "ok"
end program
