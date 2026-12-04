! A scalar pointer function result passed as an actual argument of a
! function: a value or intent(in) dummy gets the target's value, a pointer
! dummy is associated with the target, and an intent(inout) dummy is the
! target itself, so writes through it change the target.
module pointer_function_result_06_m
    implicit none
    integer, target :: t = 3
    integer, target :: arr(3) = [1, 2, 3]
    character(len=5), target :: st = "hello"
contains
    function ip() result(r)
        integer, pointer :: r
        r => t
    end function

    function ap() result(r)
        integer, pointer :: r(:)
        r => arr
    end function

    function sp() result(r)
        character(len=5), pointer :: r
        r => st
    end function

    integer function byval(x)
        integer, value :: x
        x = x + 100
        byval = x
    end function

    integer function byref(x)
        integer, intent(in) :: x
        byref = x + 1
    end function

    pure integer function pureg(x)
        integer, intent(in) :: x
        pureg = x + 2
    end function

    elemental integer function el(x)
        integer, intent(in) :: x
        el = 2*x
    end function

    integer function fptr(p)
        integer, pointer, intent(in) :: p
        integer, pointer :: q
        fptr = 0
        if (associated(p, t)) fptr = 1
        q => p
        q = q + 100
    end function

    integer function finout(x)
        integer, intent(inout) :: x
        x = x + 10
        finout = x
    end function

    integer function slen(s)
        character(len=*), intent(in) :: s
        slen = len_trim(s)
    end function
end module

program pointer_function_result_06
    use pointer_function_result_06_m
    implicit none
    integer :: k
    integer, allocatable :: a(:)

    if (byval(ip()) /= 103) error stop
    if (t /= 3) error stop
    if (byref(ip()) /= 4) error stop
    k = pureg(ip())
    if (k /= 5) error stop
    if (el(ip()) /= 6) error stop
    if (slen(sp()) /= 5) error stop

    k = fptr(ip())
    if (k /= 1) error stop
    if (t /= 103) error stop

    k = finout(ip())
    if (k /= 113) error stop
    if (t /= 113) error stop

    k = byref(ip()) + pureg(ip())
    if (k /= 229) error stop

    allocate(a, source=ap())
    if (any(a /= [1, 2, 3])) error stop

    print *, "ok"
end program
