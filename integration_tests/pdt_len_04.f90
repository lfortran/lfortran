! Default values of length type parameters: a type spec without a param
! list, several len defaults partly overridden by keyword, a kind default
! with the len given by keyword, and a default converted to the kind of
! the parameter (7.5.3.1, 7.5.9, C797).
module pdt_len_04_m
    implicit none
    type :: dflt(n)
        integer, len :: n = 4
        integer :: a(n)
    end type

    type :: box(rows, cols, depth)
        integer, len :: rows = 2, cols = 3, depth = 1
        real :: v(rows, cols, depth)
    end type

    type :: kl(k, n)
        integer, kind :: k = kind(0.0)
        integer, len :: n = 2
        real(k) :: x(n)
    end type

    type :: wide(n)
        integer(8), len :: n = 3
        integer :: a(n)
    end type
end module

program pdt_len_04
    use pdt_len_04_m
    implicit none
    type(dflt) :: d0
    type(dflt(7)) :: d1
    type(dflt(n=1)) :: d2
    type(box) :: b0
    type(box(cols=5)) :: b1
    type(box(4, depth=2)) :: b2
    type(box(depth=3, rows=1)) :: b3
    type(kl(n=6)) :: k0
    type(kl(kind(0.0d0))) :: k1
    type(kl) :: k2
    type(wide) :: w

    if (d0%n /= 4 .or. size(d0%a) /= 4) error stop "d0"
    if (d1%n /= 7 .or. size(d1%a) /= 7) error stop "d1"
    if (d2%n /= 1 .or. size(d2%a) /= 1) error stop "d2"

    if (b0%rows /= 2 .or. b0%cols /= 3 .or. b0%depth /= 1) error stop "b0 params"
    if (any(shape(b0%v) /= [2, 3, 1])) error stop "b0 shape"
    if (b1%rows /= 2 .or. b1%cols /= 5 .or. b1%depth /= 1) error stop "b1 params"
    if (any(shape(b1%v) /= [2, 5, 1])) error stop "b1 shape"
    if (b2%rows /= 4 .or. b2%cols /= 3 .or. b2%depth /= 2) error stop "b2 params"
    if (any(shape(b2%v) /= [4, 3, 2])) error stop "b2 shape"
    if (b3%rows /= 1 .or. b3%cols /= 3 .or. b3%depth /= 3) error stop "b3 params"
    if (size(b3%v) /= 9) error stop "b3 size"

    if (k0%k /= kind(0.0) .or. k0%n /= 6) error stop "k0 params"
    if (kind(k0%x) /= kind(0.0) .or. size(k0%x) /= 6) error stop "k0 x"
    if (k1%k /= kind(0.0d0) .or. k1%n /= 2) error stop "k1 params"
    if (kind(k1%x) /= kind(0.0d0) .or. size(k1%x) /= 2) error stop "k1 x"
    if (k2%k /= kind(0.0) .or. k2%n /= 2) error stop "k2 params"

    if (w%n /= 3_8) error stop "w%n"
    if (kind(w%n) /= 8) error stop "kind(w%n)"
    if (size(w%a) /= 3) error stop "size(w%a)"

    d0%a = [1, 2, 3, 4]
    b2%v = 1.0
    b2%v(4, 3, 2) = 5.0
    if (sum(d0%a) /= 10) error stop "sum(d0%a)"
    if (sum(b2%v) /= 28.0) error stop "sum(b2%v)"

    print *, "ok"
end program
