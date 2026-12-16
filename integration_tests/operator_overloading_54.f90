module operator_overloading_54_mod
    implicit none
    type :: vec_t
        integer :: v
    end type
    interface operator(*)
        module procedure mul_vec
    end interface
    interface operator(/)
        module procedure div_vec
    end interface
contains
    function mul_vec(a, b) result(r)
        type(vec_t), intent(in) :: a, b
        integer :: r
        r = a%v * b%v
    end function

    function div_vec(a, b) result(r)
        type(vec_t), intent(in) :: a, b
        integer :: r
        r = a%v / b%v
    end function
end module

program operator_overloading_54
    use operator_overloading_54_mod
    implicit none
    type(vec_t) :: x(2)
    integer :: r1, r2, r3, r4

    x(1) = vec_t(12)
    x(2) = vec_t(4)

    ! Fortran operator precedence: * and / bind tighter than unary - and +
    ! so -x(1)*x(2) must be parsed as -(x(1)*x(2)), not (-x(1))*x(2).
    r1 = -x(1) * x(2)
    r2 = -x(1) / x(2)
    r3 = +x(1) * x(2)
    r4 = +x(1) / x(2)

    print *, r1, r2, r3, r4
    if (r1 /= -48) error stop 1
    if (r2 /= -3) error stop 2
    if (r3 /= 48) error stop 3
    if (r4 /= 3) error stop 4
end program
