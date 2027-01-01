! SHAPE of arrays with extents known only at run time, converted to another
! type or kind by assignments and operations
module shape_conversion_01_mod
implicit none
type :: header
    integer(8) :: dim(4) = 1
    real :: size(2) = 0
end type
contains
    subroutine fill(n, h, z)
        integer, intent(in) :: n(2)
        type(header), intent(out) :: h
        complex, intent(out) :: z(2)
        real :: a(n(1), n(2)), b(0:n(1), 3)
        integer(8) :: d(2)
        real(8) :: x(2)
        integer(2) :: k(2)
        a = 1
        h%dim(1:2) = shape(a)
        h%size = shape(b)
        d = shape(b)
        if (any(d /= [n(1) + 1, 3])) error stop 1
        x = shape(a)*0.5d0
        if (any(abs(x - n*0.5d0) > 1.0d-12)) error stop 2
        k = shape(a)
        if (any(k /= n)) error stop 3
        z = shape(a)
        if (sum(a) /= product(shape(a))) error stop 4
    end subroutine
end module

program shape_conversion_01
    use shape_conversion_01_mod
    implicit none
    type(header) :: h
    complex :: z(2)
    integer(8) :: c(2)
    real :: fixed(5, 6)
    call fill([3, 4], h, z)
    if (any(h%dim /= [3, 4, 1, 1])) error stop 5
    if (any(h%size /= [4.0, 3.0])) error stop 6
    if (any(z /= [(3.0, 0.0), (4.0, 0.0)])) error stop 7
    c = shape(fixed)
    if (any(c /= [5, 6])) error stop 8
    print *, h%dim
end program
