! Procedures that external_48.f90 calls through interface bodies.
subroutine before_slope(rate)
    implicit none
    interface
        real(8) function slope(curve, at)
            implicit none
            real(8), external :: curve
            real(8), intent(in) :: at
        end function
    end interface
    real(8), external :: parabola
    real(8), intent(out) :: rate
    rate = slope(parabola, 1.0d0)
end subroutine

real(8) function slope(curve, at)
    implicit none
    interface
        real(8) function curve(x)
            implicit none
            real(8), intent(in) :: x
        end function
    end interface
    real(8), intent(in) :: at
    slope = (curve(at + 0.5d0) - curve(at - 0.5d0))
end function

subroutine zigzag(turn, position)
    implicit none
    interface
        subroutine turn(place, distance)
            implicit none
            integer, intent(inout) :: place
            integer, intent(in) :: distance
        end subroutine
    end interface
    integer, intent(inout) :: position
    call turn(position, 4)
    call turn(position, 10)
end subroutine

real(8) function parabola(x)
    implicit none
    real(8), intent(in) :: x
    parabola = x**2
end function

subroutine turn_left(place, distance)
    implicit none
    integer, intent(inout) :: place
    integer, intent(in) :: distance
    place = -place - distance
end subroutine
