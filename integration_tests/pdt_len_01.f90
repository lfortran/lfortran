! Basic length type parameter: a rank-1 array component and a character
! component sized by the len parameter, objects declared with constant
! len values (literals, named-constant expressions, keyword or positional),
! type parameter inquiry, the default kind of the len parameter, and an
! explicit-len dummy (7.5.3.1, 7.5.4.1, 7.5.9, 9.4.5).
module pdt_len_01_m
    implicit none
    type :: vec(n)
        integer, len :: n
        real :: a(n)
        character(len=n) :: s
        integer :: tag
    end type
contains
    integer function count3(v)
        type(vec(3)), intent(in) :: v
        count3 = v%n + size(v%a)
    end function
end module

program pdt_len_01
    use pdt_len_01_m
    implicit none
    integer, parameter :: nc = 2
    type(vec(3)) :: x
    type(vec(n=5)) :: y
    type(vec(2*nc + 1)) :: z
    type(vec(n=3)) :: w
    integer :: i

    if (x%n /= 3) error stop "x%n"
    if (y%n /= 5) error stop "y%n"
    if (kind(x%n) /= kind(0)) error stop "kind(x%n)"
    if (size(x%a) /= 3) error stop "size(x%a)"
    if (size(y%a) /= 5) error stop "size(y%a)"
    if (z%n /= 5 .or. size(z%a) /= 5) error stop "z from named-constant expression"
    if (count3(x) /= 6) error stop "count3(x)"
    if (count3(w) /= 6) error stop "count3(w) with keyword-declared actual"

    do i = 1, x%n
        x%a(i) = real(i)
    end do
    x%s = "abc"
    x%tag = 7
    y%a = 2.5
    y%s = "hello"
    y%tag = -1

    if (any(x%a /= [1.0, 2.0, 3.0])) error stop "x%a values"
    if (x%s /= "abc") error stop "x%s value"
    if (x%tag /= 7) error stop "x%tag"
    if (any(y%a /= 2.5)) error stop "y%a values"
    if (y%s /= "hello") error stop "y%s value"
    if (y%tag /= -1) error stop "y%tag"
    if (sum(x%a) /= 6.0) error stop "sum(x%a)"

    ! Truncation of a character assignment to a len-sized component
    x%s = "abcdef"
    if (x%s /= "abc") error stop "x%s truncation"
    ! Padding
    y%s = "ab"
    if (y%s /= "ab   ") error stop "y%s padding"

    print *, "ok"
end program
