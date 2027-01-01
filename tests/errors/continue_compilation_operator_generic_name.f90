! The name in an operator or assignment interface must be that of a procedure. A
! generic interface without a specific procedure of its name is none.
module operator_not_procedure
    implicit none
    type :: t
        integer :: i = 0
    end type
    interface add
        module procedure add1
    end interface
    interface asg
        module procedure asg1
    end interface
    interface operator(+)
        procedure add  ! {Error}
    end interface
    interface assignment(=)
        procedure asg  ! {Error}
    end interface
contains
    type(t) function add1(x, y)
        type(t), intent(in) :: x, y
        add1%i = x%i + y%i
    end function
    subroutine asg1(x, y)
        type(t), intent(out) :: x
        integer, intent(in) :: y
        x%i = y
    end subroutine
end module
