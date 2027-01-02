! A dummy function that is declared only with a type hides the INTRINSIC
! statement of the host, see #15648.
program explicit_intrinsic_03
    implicit none
    intrinsic :: sin
    interface
        real function add_one(x)
            real, intent(in) :: x
        end function
    end interface

    call apply(add_one)
    if (abs(sin(0.0)) > 1e-6) error stop 1
    print *, "ok"

contains

    subroutine apply(sin)
        real :: sin
        if (abs(sin(3.0) - 4.0) > 1e-6) error stop 2
    end subroutine

end program

real function add_one(x)
    implicit none
    real, intent(in) :: x
    add_one = x + 1
end function
