! An allocatable function result of an extended type passed as an actual
! argument of a function is not copied with the defined assignment that the
! type inherits (#17009), and the function is referenced once.
module defined_assignment_08_m
    implicit none
    integer :: ncopy = 0, nmake = 0

    type :: base
        integer :: k = 0
    contains
        procedure :: copy
        generic :: assignment(=) => copy
    end type

    type, extends(base) :: child
        integer :: i = 0
        integer, allocatable :: a(:)
    end type

contains

    subroutine copy(lhs, rhs)
        class(base), intent(inout) :: lhs
        class(base), intent(in) :: rhs
        ncopy = ncopy + 1
        lhs%k = rhs%k + 100
    end subroutine

    function make(v, n) result(r)
        class(*), intent(in) :: v
        integer, intent(in) :: n
        type(child), allocatable :: r
        integer :: j
        nmake = nmake + 1
        allocate(r)
        r%k = 3
        r%a = [(j, j = 1, n)]
        select type (v)
        type is (integer)
            r%i = v
        class default
            r%i = -1
        end select
    end function

    integer function getk(x)
        type(child), intent(in) :: x
        getk = 1000*x%i + 10*sum(x%a) + x%k
    end function

end module

program defined_assignment_08
    use defined_assignment_08_m
    implicit none
    class(*), allocatable :: v
    integer :: j, k

    allocate(v, source=7)

    k = getk(make(v, 2))
    if (k /= 7033) error stop
    if (ncopy /= 0) error stop
    if (nmake /= 1) error stop

    k = getk(make(v, 3)) + 1
    if (k /= 7064) error stop
    if (ncopy /= 0) error stop
    if (nmake /= 2) error stop

    do j = 1, 5
        k = getk(make(v, j))
        if (k /= 7003 + 10*(j*(j + 1)/2)) error stop
    end do
    if (ncopy /= 0) error stop
    if (nmake /= 7) error stop
    print *, ncopy, nmake
end program
