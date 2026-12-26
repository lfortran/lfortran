module complex_part_subscript_01_m
    ! The real and imaginary part of an array element whose subscripts are
    ! expressions of arrays or function references
    implicit none
    integer :: calls = 0
contains
    integer function f(i)
        integer, intent(in) :: i
        calls = calls + 1
        f = i
    end function
end module

program complex_part_subscript_01
    use complex_part_subscript_01_m
    implicit none
    type :: spectrum_t
        complex :: z(4) = (0.0, 0.0)
    end type
    type(spectrum_t) :: w
    complex :: s(4), t(2, 2)
    real :: e, x(4)
    s = [(1.0, 2.0), (3.0, -7.0), (0.0, 1.0), (2.0, 2.0)]
    t = reshape(s, [2, 2])
    x = 1
    e = sign(0.5, s(maxloc(abs(s%im), dim=1))%im)
    if (e /= -0.5) error stop 1
    e = s(minloc(s%re + x, dim=1))%re
    if (e /= 0.0) error stop 2
    if (sum(x*s(maxloc(abs(s%im), dim=1))%re) /= 12.0) error stop 3
    x = x + s(f(2))%im
    if (any(x /= -6.0) .or. calls /= 1) error stop 4
    if (t(maxval(int(t%re)) - 2, f(1))%im /= 2.0) error stop 5
    if (calls /= 2) error stop 6
    x = [s(sum([1, f(1)]))%re, s(maxloc(-s%re, dim=1))%im, s(1)%re, s(f(4))%im]
    if (any(x /= [3.0, 1.0, 1.0, 2.0])) error stop 7
    s(maxloc(abs(s%im), dim=1))%im = 5
    if (s(2) /= (3.0, 5.0)) error stop 8
    s(f(1))%re = s(maxloc(s%im, dim=1))%re + 1
    if (s(1) /= (4.0, 2.0)) error stop 9
    if (.not. s(maxloc(abs(s%im), dim=1))%im > 4) error stop 10
    w%z(3) = (1.0, 6.0)
    e = w%z(maxloc(abs(w%z%im), dim=1))%im
    if (e /= 6.0) error stop 11
    print *, "ok"
end program
