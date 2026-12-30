! An interface of an external procedure declares a dummy argument as an object
! of the parent type, and the definition as one of the extended type, or as a
! scalar that is only passed on. The object is passed as an address in all cases.
! GFortran accepts this with a warning.
module external_class_mismatch_01_m
    implicit none
    type :: base
        integer :: n = 2
    end type
    type, extends(base) :: child
        integer :: k = 5
    end type
    abstract interface
        real function rate(self, x)
            import :: base
            class(base), intent(in) :: self
            real, intent(in) :: x
        end function
        subroutine driver(obj, f, x, r)
            import :: base
            class(base), intent(inout) :: obj
            external :: f
            real, intent(in) :: x
            real, intent(out) :: r
        end subroutine
    end interface
end module
program external_class_mismatch_01
    use external_class_mismatch_01_m
    implicit none
    procedure(rate) :: growth
    procedure(driver) :: relay
    external :: store
    type(child) :: c
    class(base), allocatable :: p
    real :: r
    if (growth(c, 2.0) /= 12) error stop 1
    call relay(c, store, 3.0, r)
    if (r /= 15) error stop 2
    if (c%n /= 3) error stop 3
    allocate(child :: p)
    if (growth(p, 1.0) /= 7) error stop 4
    print *, "ok"
end program
real function growth(self, x)
    use external_class_mismatch_01_m, only: child
    implicit none
    class(child), intent(in) :: self
    real, intent(in) :: x
    growth = self%k*x + self%n
end function
subroutine relay(obj, f, x, r)
    implicit none
    real :: obj
    external :: f
    real, intent(in) :: x
    real, intent(out) :: r
    call f(obj, x, r)
end subroutine
subroutine store(self, x, r)
    use external_class_mismatch_01_m, only: child
    implicit none
    class(child), intent(inout) :: self
    real, intent(in) :: x
    real, intent(out) :: r
    r = self%k*x
    self%n = self%n + 1
end subroutine
