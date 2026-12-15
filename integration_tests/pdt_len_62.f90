! Extensions of mixed parameterization: an extension that adds a kind
! parameter to a len-parameterized parent, a len-parameterized type extending
! a non-parameterized parent whose default initialization still applies, and
! an abstract base with only a len parameter (7.5.7.2, 7.5.4.6, 7.5.5).
module pdt_len_62_m
    implicit none
    type :: plain
        integer :: id = 11
        real :: w = 2.5
    end type
    type, extends(plain) :: sized(n)
        integer, len :: n
        integer :: v(n)
        integer :: flag = -1
    end type
    type :: lbase(n)
        integer, len :: n
        integer :: a(n)
    end type
    type, extends(lbase) :: lkext(k)
        integer, kind :: k
        real(k) :: r(n)
    end type
    type, abstract :: shape_t(n)
        integer, len :: n
        real :: c(n)
    contains
        procedure(measure_i), deferred :: measure
    end type
    abstract interface
        real function measure_i(self)
            import :: shape_t
            class(shape_t(*)), intent(in) :: self
        end function
    end interface
    type, extends(shape_t) :: poly
    contains
        procedure :: measure => poly_measure
    end type
contains
    integer function rt(n)
        integer, intent(in) :: n
        rt = n + command_argument_count()
    end function
    real function poly_measure(self)
        class(poly(*)), intent(in) :: self
        poly_measure = sum(self%c) * self%n
    end function
    real function generic_measure(s)
        class(shape_t(*)), intent(in) :: s
        generic_measure = s%measure()
    end function
    subroutine run(n)
        integer, intent(in) :: n
        type(sized(n)) :: s
        type(lkext(n, 8)) :: e8
        type(lkext(k=4, n=n)) :: e4
        type(poly(n)) :: p
        if (s%id /= 11 .or. s%w /= 2.5 .or. s%flag /= -1) error stop "default init runtime"
        if (size(s%v) /= n .or. s%plain%id /= 11) error stop "sized runtime"
        if (kind(e8%r) /= 8 .or. kind(e4%r) /= 4) error stop "kind ext"
        if (size(e8%r) /= n .or. size(e4%a) /= n .or. e8%lbase%n /= n) error stop "size ext"
        p%c = 1.0
        if (generic_measure(p) /= real(n*n)) error stop "abstract runtime"
    end subroutine
end module

program pdt_len_62
    use pdt_len_62_m
    implicit none
    type(sized(4)) :: s
    type(lkext(3, 8)) :: e
    type(poly(2)) :: p

    if (s%id /= 11 .or. s%w /= 2.5 .or. s%flag /= -1) error stop "default init"
    if (size(s%v) /= 4 .or. s%n /= 4) error stop "sized"
    if (e%n /= 3 .or. e%k /= 8 .or. kind(e%r) /= 8) error stop "lkext params"
    e%a = [1, 2, 3]
    e%r = real(e%a, 8) / 2
    if (abs(sum(e%r) - 3.0_8) > 1e-12_8) error stop "lkext values"
    p%c = [1.0, 2.0]
    if (p%measure() /= 6.0) error stop "abstract measure"
    if (generic_measure(p) /= 6.0) error stop "abstract dispatch"
    call run(rt(5))
    call run(rt(1))
    print *, "ok"
end program
