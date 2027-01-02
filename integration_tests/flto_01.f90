program flto_01
    use flto_01_mod, only: square, add_scaled
    implicit none
    integer :: s
    real(8) :: a(4), b(4), c(4)

    s = square(7)
    if (s /= 49) error stop 1

    a = [1.0d0, 2.0d0, 3.0d0, 4.0d0]
    b = [10.0d0, 20.0d0, 30.0d0, 40.0d0]
    call add_scaled(4, a, b, 2.0d0, c)
    if (abs(c(1) - 21.0d0) > 1.0d-12) error stop 2
    if (abs(c(4) - 84.0d0) > 1.0d-12) error stop 3
    print *, s
end program flto_01
