module operator_overloading_60_types
    implicit none
    type :: t
        integer :: i = 0
    end type
contains
    type(t) function sub(x, y)
        type(t), intent(in) :: x, y
        sub%i = x%i - y%i
    end function
end module

module operator_overloading_60_ops
    use operator_overloading_60_types
    implicit none
    private
    public :: t, sub, add, mul, neg, asg
    public :: operator(+), operator(-), operator(*), operator(.p.), &
        operator(.neg.), assignment(=)

    ! The operator before the generic interface of the same procedure
    interface operator(+)
        module procedure add, add_int
    end interface
    interface add
        module procedure add, add3
    end interface

    ! The generic interface first
    interface mul
        module procedure mul
    end interface
    interface operator(*)
        module procedure mul
    end interface

    interface operator(.p.)
        module procedure add, mul_int
    end interface

    interface neg
        module procedure neg
    end interface
    interface operator(.neg.)
        module procedure neg
    end interface

    ! A use associated specific procedure
    interface sub
        module procedure sub, sub_int
    end interface
    interface operator(-)
        module procedure sub, neg
    end interface

    interface assignment(=)
        module procedure asg, asg_real
    end interface
    interface asg
        module procedure asg
    end interface
contains
    type(t) function add(x, y)
        type(t), intent(in) :: x, y
        add%i = x%i + y%i
    end function

    type(t) function add_int(x, y)
        type(t), intent(in) :: x
        integer, intent(in) :: y
        add_int%i = x%i + 10*y
    end function

    type(t) function add3(x, y, z)
        type(t), intent(in) :: x, y, z
        add3%i = x%i + y%i + z%i
    end function

    type(t) function mul(x, y)
        type(t), intent(in) :: x, y
        mul%i = x%i*y%i
    end function

    type(t) function mul_int(x, y)
        type(t), intent(in) :: x
        integer, intent(in) :: y
        mul_int%i = x%i*y
    end function

    type(t) function neg(x)
        type(t), intent(in) :: x
        neg%i = -x%i
    end function

    type(t) function sub_int(x, y)
        type(t), intent(in) :: x
        integer, intent(in) :: y
        sub_int%i = x%i - 10*y
    end function

    subroutine asg(x, y)
        type(t), intent(out) :: x
        integer, intent(in) :: y
        x%i = y
    end subroutine

    subroutine asg_real(x, y)
        type(t), intent(out) :: x
        real, intent(in) :: y
        x%i = 100*nint(y)
    end subroutine
end module
