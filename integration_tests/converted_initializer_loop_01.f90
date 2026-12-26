! Large arrays whose initial value is a converted implied do loop. The program
! fills them by loops; their elements are not stored in the executable.
! converted_initializer_loop_01_size checks the size of the generated code.
program converted_initializer_loop_01
    implicit none
    integer, parameter :: n = 60000
    integer :: i
    real :: x(n) = [(cmplx(i, 2), i=1, n)]
    integer :: k(n) = [(cmplx(i, 2), i=1, n)]
    integer :: k4(n) = [(i*0.5, i=1, n)]
    integer(1) :: k1(n) = [(mod(i, 100)*1.25, i=1, n)]
    integer(2) :: k2(n) = [(mod(i, 100)*1.5, i=1, n)]

    if (x(1) /= 1 .or. x(777) /= 777 .or. x(n) /= n) error stop 1
    if (k(1) /= 1 .or. k(777) /= 777 .or. k(n) /= n) error stop 2
    if (k1(1) /= 1 .or. k1(99) /= 123 .or. k1(n) /= 0) error stop 3
    if (k2(1) /= 1 .or. k2(99) /= 148 .or. k2(n) /= 0) error stop 4
    if (k4(1) /= 0 .or. k4(777) /= 388 .or. k4(n) /= n/2) error stop 5
    print *, "ok"
end program
