! A temporary that holds an actual argument of an extended type is not
! initialised by the defined assignment that the type inherits (#17009).
module defined_assignment_05_m
    implicit none
    integer :: ncopy = 0

    type :: base
        integer :: k = 0
    contains
        procedure :: copy
        generic :: assignment(=) => copy
    end type

    type, extends(base) :: child
        integer :: i = 0
        type(child), pointer :: p => null()
    end type

contains

    subroutine copy(lhs, rhs)
        class(base), intent(inout) :: lhs
        class(base), intent(in) :: rhs
        ncopy = ncopy + 1
        lhs%k = rhs%k + 100
    end subroutine

    function make(v) result(r)
        class(*), intent(in) :: v
        type(child) :: r
        r%k = 3
        select type (v)
        type is (integer)
            r%i = v
        class default
            r%i = -1
        end select
    end function

    subroutine show(x, k, i)
        type(child), intent(in) :: x
        integer, intent(in) :: k, i
        if (x%k /= k) error stop
        if (x%i /= i) error stop
        if (associated(x%p)) error stop
    end subroutine

end module

program defined_assignment_05
    use defined_assignment_05_m
    implicit none
    class(*), allocatable :: v
    type(child) :: a, b

    allocate(v, source=7)

    call show(make(1), 3, 1)
    if (ncopy /= 0) error stop

    call show(child(), 0, 0)
    if (ncopy /= 0) error stop

    call show(child(k=5, i=6), 5, 6)
    if (ncopy /= 0) error stop

    call show(make(v), 3, 7)
    if (ncopy /= 0) error stop

    ! An assignment statement still calls the inherited defined assignment.
    b%k = 1
    a = b
    if (ncopy /= 1) error stop
    if (a%k /= 101) error stop
    print *, ncopy
end program
