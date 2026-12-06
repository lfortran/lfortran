! Type parameter inquiry: x%n is a scalar even when x is an array, a
! section or a rank-2 array; nested inquiry x%inner%m; inquiry through
! an associate name; inquiries in constant expressions for objects with
! constant type parameters (named constants and kind selectors); and the
! kind of the inquiry (9.4.5 incl. NOTE 1, 10.1.9.2, 10.1.12).
module pdt_len_11_m
    implicit none
    type :: inner(m)
        integer, len :: m
        integer :: v(m)
    end type

    type :: outer(k, n)
        integer, kind :: k
        integer, len :: n
        real(k) :: a(n)
        type(inner(n + 1)) :: in
    end type

    type :: wide(n)
        integer(8), len :: n
        integer :: a(n)
    end type
end module

program pdt_len_11
    use pdt_len_11_m
    implicit none
    type(outer(8, 3)) :: y
    type(outer(4, 2)) :: arr(5)
    type(outer(4, 6)) :: grid(2, 3)
    type(wide(7)) :: w
    integer, parameter :: ny = y%n
    integer, parameter :: nin = y%in%m
    integer, parameter :: nw = w%n
    real(y%k) :: z
    integer :: tmp(y%n)

    if (ny /= 3) error stop "ny"
    if (nin /= 4) error stop "nin"
    if (nw /= 7) error stop "nw"
    if (kind(z) /= 8) error stop "kind(z)"
    if (size(tmp) /= 3) error stop "size(tmp)"

    if (y%k /= 8 .or. y%n /= 3) error stop "y params"
    if (y%in%m /= 4) error stop "y%in%m"
    if (size(y%in%v) /= 4) error stop "size(y%in%v)"

    ! An inquiry on an array is a scalar.
    if (size(shape(arr%n)) /= 0) error stop "arr%n is not scalar"
    if (arr%n /= 2) error stop "arr%n"
    if (arr(2:4)%n /= 2) error stop "arr(2:4)%n"
    if (arr(3)%n /= 2) error stop "arr(3)%n"
    if (arr%k /= 4) error stop "arr%k"
    if (arr%in%m /= 3) error stop "arr%in%m"
    if (size(shape(grid%n)) /= 0) error stop "grid%n is not scalar"
    if (grid%n /= 6) error stop "grid%n"
    if (grid(2, 3)%n /= 6) error stop "grid(2,3)%n"
    if (grid(1:2, 2:)%n /= 6) error stop "grid section %n"
    if (grid(1, :)%in%m /= 7) error stop "grid(1,:)%in%m"
    if (size(arr(1)%a) /= arr%n) error stop "size vs inquiry"

    ! Kind of the inquiry is the kind of the type parameter.
    if (kind(y%n) /= kind(0)) error stop "kind(y%n)"
    if (kind(w%n) /= 8) error stop "kind(w%n)"
    if (kind(arr%n) /= kind(0)) error stop "kind(arr%n)"

    ! Inquiry through an associate name and in an expression.
    associate (a => arr(4), g => grid(:, 2), c => y%in)
        if (a%n /= 2) error stop "associate a%n"
        if (g%n /= 6) error stop "associate g%n"
        if (size(g) /= 2) error stop "associate size(g)"
        if (c%m /= 4) error stop "associate c%m"
        if (a%n * c%m + g%n /= 14) error stop "inquiries in an expression"
    end associate

    call check_dummy(y)
    print *, "ok"
contains
    subroutine check_dummy(x)
        type(outer(8, *)), intent(in) :: x
        real(x%k) :: local
        integer :: work(x%n, x%in%m)
        if (kind(local) /= 8) error stop "kind from dummy inquiry"
        if (any(shape(work) /= [3, 4])) error stop "automatic array from dummy inquiries"
    end subroutine
end program
