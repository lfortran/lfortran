! A dummy procedure with an interface body hides the generic interface of the
! same name that its host has by use or host association.
module generic_interface_dummy_procedure_09_m
    implicit none
    interface f
        module procedure f1
    end interface
    interface s
        module procedure s1, s2
    end interface
contains
    integer function f1(x)
        integer, intent(in) :: x
        f1 = x + 1
    end function
    subroutine s1(x)
        integer, intent(inout) :: x
        x = x + 10
    end subroutine
    subroutine s2(x)
        real, intent(inout) :: x
        x = x + 20
    end subroutine
end module

program generic_interface_dummy_procedure_09
    use generic_interface_dummy_procedure_09_m
    implicit none
    integer :: y
    real :: r
    y = 0
    call apply(f1, s1, y)
    if (y /= 12) error stop 1
    call apply(third, s3, y)
    if (y /= 34) error stop 2
    ! The generic interfaces are still accessible in the host
    if (f(5) /= 6) error stop 3
    y = 1
    call s(y)
    if (y /= 11) error stop 4
    r = 1
    call s(r)
    if (abs(r - 21) > 1e-5) error stop 5
    print *, "ok"
contains
    subroutine apply(f, s, y)
        interface
            integer function f(x)
                integer, intent(in) :: x
            end function
            subroutine s(x)
                integer, intent(inout) :: x
            end subroutine
        end interface
        integer, intent(out) :: y
        y = f(1)
        call s(y)
    end subroutine
    integer function third(x)
        integer, intent(in) :: x
        third = x + 3
    end function
    subroutine s3(x)
        integer, intent(inout) :: x
        x = x + 30
    end subroutine
end program
