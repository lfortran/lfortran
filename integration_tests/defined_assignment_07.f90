! A temporary that holds a finalizable allocatable function result passed as
! an actual argument of an extended type is not initialised by the defined
! assignment that the type inherits (#17009), and no object that the program
! never defined, such as a default-initialised temporary, is finalized.
module defined_assignment_07_m
    implicit none
    integer :: ncopy = 0, nfin = 0, nbad = 0

    type :: base
        integer :: k = 0
    contains
        procedure :: copy
        generic :: assignment(=) => copy
    end type

    type, extends(base) :: child
        integer :: i = 0
    contains
        final :: fin
    end type

    interface operator(+)
        module procedure add_child
    end interface

contains

    subroutine copy(lhs, rhs)
        class(base), intent(inout) :: lhs
        class(base), intent(in) :: rhs
        ncopy = ncopy + 1
        lhs%k = rhs%k + 100
    end subroutine

    subroutine fin(x)
        type(child), intent(inout) :: x
        nfin = nfin + 1
        if (x%i == 0) nbad = nbad + 1
    end subroutine

    function make(n) result(r)
        integer, intent(in) :: n
        type(child), allocatable :: r
        allocate(r)
        r%k = 3
        r%i = n
    end function

    function makev(v, n) result(r)
        class(*), intent(in) :: v
        integer, intent(in) :: n
        type(child), allocatable :: r
        allocate(r)
        r%k = -1
        select type (v)
        type is (integer)
            r%k = v
        end select
        r%i = n
    end function

    function add_child(a, b) result(r)
        type(child), intent(in) :: a, b
        type(child), allocatable :: r
        allocate(r)
        r%k = a%k + b%k
        r%i = a%i + b%i
    end function

    subroutine show(x, k, n)
        type(child), intent(in) :: x
        integer, intent(in) :: k, n
        if (x%k /= k) error stop
        if (x%i /= n) error stop
    end subroutine

    subroutine work(v)
        class(*), intent(in) :: v
        type(child) :: a, b
        integer :: j
        call show(make(7), 3, 7)
        if (nfin > 1) error stop
        if (nbad /= 0) error stop
        do j = 1, 3
            call show(make(j), 3, j)
            if (nfin > j + 1) error stop
            if (nbad /= 0) error stop
        end do
        do j = 1, 3
            call show(makev(v, j), 5, j)
            if (nbad /= 0) error stop
        end do
        a%k = 1; a%i = 2
        b%k = 2; b%i = 3
        call show(a + b, 3, 5)
        if (nbad /= 0) error stop
        do j = 1, 2
            b%i = j
            call show(a + b, 3, 2 + j)
            if (nbad /= 0) error stop
        end do
    end subroutine

end module

program defined_assignment_07
    use defined_assignment_07_m
    implicit none
    call work(5)
    if (ncopy /= 0) error stop
    if (nbad /= 0) error stop
    ! Locals a and b are always finalized; older GFortran versions do not
    ! finalize allocatable function-result temporaries.
    if (nfin < 2) error stop
    print *, ncopy, nfin
end program
