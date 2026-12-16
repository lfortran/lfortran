! A temporary that holds an allocatable function result passed as an actual
! argument of an extended type is not initialised by the defined assignment
! that the type inherits (#17009), and the function is referenced once.
module defined_assignment_06_m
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

    subroutine show(x, k, i, n)
        type(child), intent(in) :: x
        integer, intent(in) :: k, i, n
        if (x%k /= k) error stop
        if (x%i /= i) error stop
        if (size(x%a) /= n) error stop
        if (sum(x%a) /= n*(n + 1)/2) error stop
    end subroutine

end module

program defined_assignment_06
    use defined_assignment_06_m
    implicit none
    class(*), allocatable :: v
    integer :: j

    allocate(v, source=7)

    call show(make(1, 2), 3, 1, 2)
    if (ncopy /= 0) error stop
    if (nmake /= 1) error stop

    call show(make(v, 3), 3, 7, 3)
    if (ncopy /= 0) error stop
    if (nmake /= 2) error stop

    do j = 1, 5
        call show(make(v, j), 3, 7, j)
    end do
    if (ncopy /= 0) error stop
    if (nmake /= 7) error stop
    print *, ncopy
end program
