module functions_76_mod
    implicit none
contains
    pure integer function rot90(a)
        integer, intent(in) :: a(:,:)
        dimension :: rot90(size(a, 1), size(a, 2))
        rot90 = a
    end function rot90

    real function scale_vec(v, s) result(r)
        real, intent(in) :: v(:), s
        dimension :: r(size(v))
        r = v * s
    end function scale_vec

    integer function make_seq(n)
        integer, intent(in) :: n
        allocatable :: make_seq
        dimension :: make_seq(:)
        integer :: i
        allocate(make_seq(n))
        do i = 1, n
            make_seq(i) = i * 10
        end do
    end function make_seq
end module functions_76_mod

integer function ext_double(a)
    implicit none
    integer, intent(in) :: a(2)
    dimension :: ext_double(2)
    ext_double = 2 * a
end function ext_double

program functions_76
    use functions_76_mod
    ! Intentionally no `implicit none` here so `--std=f23` also exercises
    ! standalone DIMENSION on a function result with implicit typing active.
    interface
        integer function ext_double(a)
            implicit none
            integer, intent(in) :: a(2)
            dimension :: ext_double(2)
        end function ext_double
    end interface

    integer :: x(2, 2), y(2, 2), e(2), s(3)
    real :: rv(3)

    x = reshape([1, 2, 3, 4], [2, 2])
    y = rot90(x)
    if (any(y /= x)) error stop 1

    rv = scale_vec([1.0, 2.0, 3.0], 2.5)
    if (any(abs(rv - [2.5, 5.0, 7.5]) > 1.0e-6)) error stop 2

    s = make_seq(3)
    if (any(s /= [10, 20, 30])) error stop 3

    e = ext_double([4, 7])
    if (any(e /= [8, 14])) error stop 4

    if (any(copy1([42]) /= [42])) error stop 5
    if (any(make_const() /= [3, 6, 9])) error stop 6

contains

    integer function copy1(a)
        integer :: a(1)
        dimension :: copy1(1)
        copy1 = a
    end function copy1

    integer function make_const()
        dimension :: make_const(3)
        make_const = [3, 6, 9]
    end function make_const

end program functions_76
