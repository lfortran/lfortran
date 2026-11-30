! SNGL is elemental. A real(4) pointer array keeps its size, and with
! -fdefault-real-8 the result kind is the default real kind.
program default_real_8_05
    implicit none
    real(4), target :: t(2)
    real(4), pointer :: p(:)
    real :: r(2)

    t = [1.0_4, 2.0_4]
    p => t
    if (kind(sngl(p)) /= kind(1.0)) error stop "kind(sngl(p))"
    if (size(sngl(p)) /= 2) error stop "size(sngl(p))"
    r = sngl(p)
    if (abs(r(1) - 1.0) > 1.0e-6) error stop "sngl(p)(1)"
    if (abs(r(2) - 2.0) > 1.0e-6) error stop "sngl(p)(2)"
    print *, "ok"
end program
