program deprecated_option_01
    implicit none
    real :: x
    x = 1
    if (kind(x) /= 8) error stop
end program deprecated_option_01
