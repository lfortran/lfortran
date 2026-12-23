! %VAL(arg) for procedure pointers and procedure components with an implicit
! interface, and for dummy arguments with the VALUE attribute
module percent_val_03_mod
    implicit none
    type :: t
        integer :: k = 10
        procedure(), pointer, nopass :: sub => null()
        procedure(integer), pointer, nopass :: fun => null()
    contains
        procedure :: bound
        procedure :: bound_function
    end type
    interface generic
        module procedure generic_integer, generic_real
    end interface
    interface generic_function
        module procedure function_integer, function_real
    end interface
contains
    subroutine explicit(i, n)
        integer, value :: i
        integer, intent(out) :: n
        n = i + 1
        i = 0
    end subroutine

    subroutine generic_integer(i, n)
        integer, value :: i
        integer, intent(out) :: n
        n = i
    end subroutine

    subroutine generic_real(r, n)
        real, value :: r
        integer, intent(out) :: n
        n = nint(100*r)
    end subroutine

    integer function function_integer(i)
        integer, value :: i
        function_integer = i
    end function

    integer function function_real(r)
        real, value :: r
        function_real = nint(100*r)
    end function

    subroutine bound(self, i, n)
        class(t), intent(in) :: self
        integer, value :: i
        integer, intent(out) :: n
        n = self%k + i
    end subroutine

    integer function bound_function(self, i)
        class(t), intent(in) :: self
        integer, value :: i
        bound_function = self%k*i
    end function
end module

program percent_val_03
    use percent_val_03_mod
    implicit none
    external :: triple
    integer, external :: negative
    procedure(), pointer :: p
    procedure(integer), pointer :: f
    type(t) :: x
    integer :: i, n

    i = 4
    p => triple
    call p(%val(i), n)
    if (n /= 12) error stop
    f => negative
    if (f(%val(i)) /= -4) error stop

    x%sub => triple
    call x%sub(%val(i + 1), n)
    if (n /= 15) error stop
    x%fun => negative
    if (x%fun(%val(i + 1)) /= -5) error stop

    call explicit(%val(i), n)
    if (n /= 5 .or. i /= 4) error stop
    call generic(%val(i), n)
    if (n /= 4) error stop
    call generic(%val(0.5), n)
    if (n /= 50) error stop
    if (generic_function(%val(i)) /= 4) error stop
    if (generic_function(%val(0.25)) /= 25) error stop
    call x%bound(%val(i), n)
    if (n /= 14) error stop
    if (x%bound_function(%val(i)) /= 40) error stop
    print *, "ok"
end program

subroutine triple(i, n)
    implicit none
    integer, value :: i
    integer :: n
    n = 3*i
    i = 0
end subroutine

integer function negative(i)
    implicit none
    integer, value :: i
    negative = -i
end function
