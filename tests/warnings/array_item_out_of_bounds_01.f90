! A constant subscript outside the bounds in a statement that is never
! executed is valid (F2023 9.5.3.1); it is reported as a warning and the
! element is not marked as in bounds (#20614).
program array_item_out_of_bounds_01
    implicit none
    integer, parameter :: n = 2
    real :: x(n)
    x = 1.0
    if (n == 3) x(3) = 5.0
end program
