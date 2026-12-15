! Array constructors and initializers of len PDTs: [t(n) :: a, b] with a
! type-spec, a constructor without type-spec whose values share the len,
! implied-DO and zero-trip constructors, explicit initialization of
! constant-len variables (implying SAVE), and named constants of PDT type
! whose type parameters and components are used in constant expressions
! (7.8, 8.2, 8.5.13, 10.1.12).
module pdt_len_15_m
    implicit none
    type :: pt(n)
        integer, len :: n
        integer :: a(n)
    end type

    type(pt(3)), parameter :: origin = pt(3)([0, 0, 0])
    type(pt(n=2)), parameter :: pair(2) = [pt(2) :: pt(2)([1, 2]), pt(2)([3, 4])]
    integer, parameter :: norigin = origin%n
    integer, parameter :: second = pair(2)%a(1)
contains
    integer function counter()
        type(pt(2)) :: c = pt(2)([0, 0])
        c%a(1) = c%a(1) + 1
        counter = c%a(1)
    end function
end module

program pdt_len_15
    use pdt_len_15_m
    implicit none
    type(pt(2)) :: u, v
    type(pt(2)) :: arr(3)
    type(pt(2)), allocatable :: grown(:)
    type(pt(4)) :: init = pt(4)([1, 2, 3, 4])
    type(pt(4)) :: inits(2) = pt(4)([9, 9, 9, 9])
    integer :: i, c

    if (norigin /= 3) error stop "norigin"
    if (second /= 3) error stop "second"
    if (origin%n /= 3 .or. any(origin%a /= 0)) error stop "origin"
    if (pair(1)%n /= 2 .or. any(pair(2)%a /= [3, 4])) error stop "pair"

    if (any(init%a /= [1, 2, 3, 4])) error stop "init"
    if (any(inits(2)%a /= 9)) error stop "inits"

    u%a = [1, 2]
    v%a = [3, 4]
    arr = [pt(2) :: u, v, u]
    if (any(arr(3)%a /= [1, 2]) .or. any(arr(2)%a /= [3, 4])) error stop "typed constructor"
    arr = [v, u, v]
    if (any(arr(1)%a /= [3, 4]) .or. any(arr(2)%a /= [1, 2])) error stop "untyped constructor"
    arr = [(pt(2)([i, -i]), i = 1, 3)]
    if (any(arr(3)%a /= [3, -3])) error stop "implied-do constructor"
    if (arr(2)%a(2) /= -2) error stop "implied-do constructor 2"

    grown = [pt(2) :: (u, i = 1, 0)]
    if (size(grown) /= 0) error stop "zero-trip constructor"
    grown = [pt(2) :: u, v, pt(2)([5, 6]), u]
    if (size(grown) /= 4) error stop "size(grown)"
    if (grown(3)%n /= 2 .or. any(grown(3)%a /= [5, 6])) error stop "grown(3)"
    if (size([pt(2) :: v, v]) /= 2) error stop "size of constructor"

    c = counter()
    c = counter()
    if (counter() /= 3) error stop "initialized local is saved"

    print *, "ok"
end program
