program default_kind_options_01
    ! Compiled with the default integer and real kinds set to 8
    implicit none
    integer :: i
    real :: x
    double precision :: d
    complex :: z
    i = huge(0_4)
    i = i + 1
    x = 1.0
    d = 1.0d0
    z = (1.0, 2.0)
    print *, kind(i), kind(x), kind(d), kind(z), i
    if (kind(i) /= 8) error stop
    if (kind(x) /= 8) error stop
    if (kind(d) /= 8) error stop
    if (kind(z) /= 8) error stop
    if (i /= 2147483648_8) error stop
    if (epsilon(x) /= epsilon(1.0_8)) error stop
end program default_kind_options_01
