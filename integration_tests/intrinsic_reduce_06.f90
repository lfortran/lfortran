! reduce with identity= of a zero-sized array gives identity
module intrinsic_reduce_06_m
    implicit none
    type :: t
        integer :: n
    end type
contains
    pure integer function iadd(x, y)
        integer, intent(in) :: x, y
        iadd = x + y
    end function

    pure function tadd(x, y) result(r)
        type(t), intent(in) :: x, y
        type(t) :: r
        r%n = x%n + y%n
    end function
end module

program intrinsic_reduce_06
    use intrinsic_reduce_06_m
    implicit none
    integer :: e(0), g(3, 0), n, k
    integer, allocatable :: f(:)
    type(t) :: te(0), s

    k = reduce(e, iadd, identity=42)
    if (k /= 42) error stop 1
    n = 0
    allocate(f(n))
    k = reduce(f, iadd, identity=43)
    if (k /= 43) error stop 2
    k = reduce(g, iadd, identity=44)
    if (k /= 44) error stop 3
    s = reduce(te, tadd, identity=t(47))
    if (s%n /= 47) error stop 4
    print *, k, s%n
end program
