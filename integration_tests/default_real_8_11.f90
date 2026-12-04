! SNGL of a real(10) or real(16) scalar constant is the numeric value.
! With -fdefault-real-8 the result is default real, not the packed payload.
program default_real_8_11
    implicit none
    real(10), parameter :: a = 1.25_10
    real(16), parameter :: c = 1.25_16
    real :: b10
    real :: b16
    b10 = sngl(a)
    b16 = sngl(c)
    if (b10 /= 1.25) error stop "real(10)"
    if (b16 /= 1.25) error stop "real(16)"
    print *, "ok"
end program
