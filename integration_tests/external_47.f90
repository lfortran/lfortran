! With implicit typing, a dummy procedure that an interface body declares only
! by EXTERNAL could be a function or a subroutine: pass one of each.
program external_47
    implicit none
    interface
        subroutine run_twice(action, counter)
            external action
            integer counter
        end subroutine
        subroutine sample(gauge, at, reading)
            external gauge
            real at, reading
        end subroutine
    end interface
    external bump
    real, external :: gauge_level
    integer :: counter
    real :: reading

    counter = 5
    call run_twice(bump, counter)
    if (counter /= 23) error stop 1

    call sample(gauge_level, 1.5, reading)
    if (abs(reading - 4.0) > 1e-6) error stop 2
end program

subroutine run_twice(action, counter)
    integer counter
    call action(counter)
    call action(counter)
end subroutine

subroutine sample(gauge, at, reading)
    real at, reading
    reading = gauge(at)
end subroutine

subroutine bump(counter)
    integer counter
    counter = 2 * counter + 1
end subroutine

real function gauge_level(at)
    real at
    gauge_level = 2.0 * at + 1.0
end function
