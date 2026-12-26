! The results of a function and of its ENTRY can be the same variable with
! other lower bounds in each declaration, and only one of them may be a TARGET.
module entry_result_storage_03_mod
    implicit none
contains
    function f(x) result(r)
        real, intent(in) :: x(3)
        real :: r(0:2), s(3)
        r(0) = x(1)
        r(1) = x(2)
        r(2) = x(3)
        return
    entry g(x) result(s)
        s(1) = 10*x(1)
        s(2) = 10*x(2)
        s(3) = 10*x(3)
        s(1) = s(1) + lbound(s, 1)
    end function

    function p(x) result(r)
        real, intent(in) :: x(3)
        real :: r(3), s(0:2)
        integer :: i
        r = x
        return
    entry q(x) result(s)
        do i = 0, 2
            s(i) = 10*x(i+1)
        end do
        s(0) = s(2) + lbound(s, 1)
    end function

    function t(x) result(r)
        real, intent(in) :: x(4)
        real :: r(4)
        real, target :: s(4)
        real, pointer :: z(:)
        r = x
        return
    entry u(x) result(s)
        s = x
        z => s
        r = z(4:1:-1)
    end function
end module

program entry_result_storage_03
    use entry_result_storage_03_mod
    implicit none
    real :: x(3), y(3), w(4)
    x = [1.0, 2.0, 3.0]
    y = f(x)
    if (any(abs(y - x) > 1e-6)) error stop 1
    y = g(x)
    if (any(abs(y - [11.0, 20.0, 30.0]) > 1e-6)) error stop 2
    y = p(x)
    if (any(abs(y - x) > 1e-6)) error stop 3
    y = q(x)
    if (any(abs(y - [30.0, 20.0, 30.0]) > 1e-6)) error stop 4
    w = t([1.0, 2.0, 3.0, 4.0])
    if (any(abs(w - [1.0, 2.0, 3.0, 4.0]) > 1e-6)) error stop 5
    w = u([1.0, 2.0, 3.0, 4.0])
    if (any(abs(w - [4.0, 3.0, 2.0, 1.0]) > 1e-6)) error stop 6
end program
