! An elemental type-bound operator is chosen before a nonelemental procedure
! of an interface for the same operator that has the same arguments.
module operator_type_bound_priority_01_m
    implicit none
    type :: t
        integer :: i = 1
    contains
        procedure :: f
        generic :: operator(.op.) => f
    end type
    interface operator(.op.)
        module procedure h, h_array
    end interface
contains
    elemental integer function f(x, y) result(r)
        class(t), intent(in) :: x
        integer, intent(in) :: y
        r = x%i + y
    end function
    integer function h(x, y) result(r)
        type(t), intent(in) :: x
        integer, intent(in) :: y
        r = 1000
    end function
    integer function h_array(x, y) result(r)
        type(t), intent(in) :: x
        logical, intent(in) :: y(:)
        r = 2000 + size(y)
    end function
end module
program operator_type_bound_priority_01
    use operator_type_bound_priority_01_m
    implicit none
    type(t) :: a, b(3)
    if ((a .op. 1) /= 2) error stop 1
    if (any((a .op. [1, 2]) /= [2, 3])) error stop 2
    if (any((b .op. 1) /= 2)) error stop 3
    if ((a .op. [.true., .false.]) /= 2002) error stop 4
    print *, "ok"
end program
