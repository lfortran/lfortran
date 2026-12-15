! Generic resolution with kind+len PDTs: specifics are distinguished only by
! the KIND parameter of their dummies while the len is assumed, so the len
! never takes part in the resolution (7.2, 15.4.3.4.5). Scalar and array
! specifics, function results whose kind and len follow the argument, and
! the standard's general_point example (generic over a kind parameter).
module pdt_len_38_m
    implicit none

    type :: field(k, n)
        integer, kind :: k = 4
        integer, len :: n
        real(k) :: v(n)
    end type

    type :: general_point(dim)
        integer, kind :: dim
        real :: coordinates(dim)
    end type

    interface describe
        module procedure :: describe4, describe8, describe8_arr
    end interface

    interface halve
        module procedure :: halve4, halve8
    end interface

    interface norm2p
        module procedure :: norm_2d, norm_3d
    end interface

contains

    integer function describe4(f)
        type(field(4, *)), intent(in) :: f
        describe4 = 4000 + f%n
    end function

    integer function describe8(f)
        type(field(8, *)), intent(in) :: f
        describe8 = 8000 + f%n
    end function

    integer function describe8_arr(f)
        type(field(8, *)), intent(in) :: f(:)
        describe8_arr = 80000 + 10 * size(f) + f(1)%n
    end function

    function halve4(f) result(r)
        type(field(n=*)), intent(in) :: f
        type(field(n=f%n)) :: r
        r%v = f%v / 2
    end function

    function halve8(f) result(r)
        type(field(k=8, n=*)), intent(in) :: f
        type(field(8, f%n)) :: r
        r%v = f%v / 2
    end function

    real function norm_2d(p)
        type(general_point(2)), intent(in) :: p
        norm_2d = sqrt(sum(p%coordinates**2))
    end function

    real function norm_3d(p)
        type(general_point(3)), intent(in) :: p
        norm_3d = -sqrt(sum(p%coordinates**2))
    end function

    subroutine run(n)
        integer, intent(in) :: n
        type(field(4, n)) :: a
        type(field(8, n + 1)) :: b(2)
        a%v = 2
        b(1)%v = 4
        if (describe(a) /= 4000 + n) error stop "run: describe(a)"
        if (describe(b(2)) /= 8000 + n + 1) error stop "run: describe(b(2))"
        if (describe(b) /= 80020 + n + 1) error stop "run: describe(b)"
        if (describe(halve(a)) /= 4000 + n) error stop "run: describe(halve(a))"
        associate (h => halve(b(1)))
            if (kind(h%v) /= 8 .or. h%n /= n + 1) error stop "run: halve(b(1)) params"
            if (any(abs(h%v - 2) > 1d-12)) error stop "run: halve(b(1)) values"
        end associate
    end subroutine

end module

program pdt_len_38
    use pdt_len_38_m
    implicit none
    type(general_point(2)) :: p2
    type(general_point(3)) :: p3

    p2%coordinates = [3.0, 4.0]
    p3%coordinates = [2.0, 3.0, 6.0]
    if (abs(norm2p(p2) - 5.0) > 1e-5) error stop "norm2p(p2)"
    if (abs(norm2p(p3) + 7.0) > 1e-5) error stop "norm2p(p3)"
    call run(3 + command_argument_count())
    call run(1 + command_argument_count())
    print *, "ok"
end program
