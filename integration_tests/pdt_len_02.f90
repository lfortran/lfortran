! Kind and len type parameters together: real(k) arrays sized by a len
! parameter, character(kind=ck, len=l), a len parameter of nondefault
! integer kind (the humongous_matrix example of 7.5.3.1 NOTE) and an
! integer(8) len parameter (7.5.3.1, 9.4.5, 10.1.9.2).
module pdt_len_02_m
    implicit none
    integer, parameter :: dp = kind(0.0d0)
    integer, parameter :: ascii = selected_char_kind("ASCII")

    type :: humongous_matrix(k, d)
        integer, kind :: k = kind(0.0)
        integer(selected_int_kind(12)), len :: d
        real(k) :: element(d, d)
    end type

    type :: mixed(rk, ck, n, l)
        integer, kind :: rk
        integer, kind :: ck
        integer, len :: n
        integer, len :: l
        real(rk) :: v(n)
        character(kind=ck, len=l) :: name
    end type

    type :: big(n)
        integer(8), len :: n
        integer :: a(n)
    end type
end module

program pdt_len_02
    use pdt_len_02_m
    implicit none
    type(humongous_matrix(k=dp, d=10)) :: mat
    type(humongous_matrix(d=3)) :: small
    type(mixed(dp, ascii, 4, 6)) :: m1
    type(mixed(rk=kind(1.0), ck=ascii, l=2, n=3)) :: m2
    type(big(5_8)) :: b

    if (mat%k /= dp) error stop "mat%k"
    if (mat%d /= 10) error stop "mat%d"
    if (kind(mat%d) /= selected_int_kind(12)) error stop "kind(mat%d)"
    if (size(mat%element) /= 100) error stop "size(mat%element)"
    if (any(shape(mat%element) /= [10, 10])) error stop "shape(mat%element)"
    if (kind(mat%element) /= dp) error stop "kind(mat%element)"
    mat%element = 1.0_dp
    mat%element(10, 10) = 2.0_dp
    if (sum(mat%element) /= 101.0_dp) error stop "sum(mat%element)"

    if (small%k /= kind(0.0)) error stop "small%k default"
    if (small%d /= 3) error stop "small%d"
    if (kind(small%element) /= kind(0.0)) error stop "kind(small%element)"
    if (size(small%element, 1) /= 3) error stop "size(small%element,1)"

    if (m1%rk /= dp .or. m1%ck /= ascii) error stop "m1 kinds"
    if (m1%n /= 4 .or. m1%l /= 6) error stop "m1 lens"
    if (kind(m1%v) /= dp) error stop "kind(m1%v)"
    if (size(m1%v) /= 4) error stop "size(m1%v)"
    if (kind(m1%name) /= ascii) error stop "kind(m1%name)"
    m1%v = [1, 2, 3, 4]
    m1%name = ascii_"fortran"
    if (m1%name /= ascii_"fortra") error stop "m1%name"
    if (sum(m1%v) /= 10.0_dp) error stop "sum(m1%v)"

    if (m2%n /= 3 .or. m2%l /= 2) error stop "m2 keyword lens"
    if (kind(m2%v) /= kind(1.0)) error stop "kind(m2%v)"
    if (size(m2%v) /= 3) error stop "m2 sizes"
    m2%name = ascii_"xyz"
    if (m2%name /= ascii_"xy") error stop "m2%name has length 2"

    if (b%n /= 5_8) error stop "b%n"
    if (kind(b%n) /= 8) error stop "kind(b%n)"
    if (size(b%a) /= 5) error stop "size(b%a)"
    b%a = [1, 2, 3, 4, 5]
    if (sum(b%a) /= 15) error stop "sum(b%a)"

    print *, "ok"
end program
