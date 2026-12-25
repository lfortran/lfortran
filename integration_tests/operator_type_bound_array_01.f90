! Type-bound operators .op. with operands that are arrays of the type, together
! with an interface for the same operator.
module operator_type_bound_array_01_mod
    implicit none

    type :: money_t
        integer :: cents = 0
    contains
        procedure, private :: add_money
        procedure, private :: add_cents
        procedure, private, pass(b) :: cents_add
        procedure, private :: negate
        generic :: operator(.plus.) => add_money, add_cents, cents_add
        generic :: operator(.neg.) => negate
    end type

    type, extends(money_t) :: gold_t
        integer :: grams = 0
    end type

    interface operator(.plus.)
        module procedure add_logicals, sum_of_arrays
    end interface

contains

    elemental function add_money(a, b) result(r)
        class(money_t), intent(in) :: a
        type(money_t), intent(in) :: b
        type(money_t) :: r
        r%cents = a%cents + b%cents
    end function

    elemental integer function add_cents(a, k) result(r)
        class(money_t), intent(in) :: a
        integer, intent(in) :: k
        r = a%cents + k
    end function

    elemental integer function cents_add(k, b) result(r)
        integer, intent(in) :: k
        class(money_t), intent(in) :: b
        r = 1000*k + b%cents
    end function

    elemental function negate(a) result(r)
        class(money_t), intent(in) :: a
        type(money_t) :: r
        r%cents = -a%cents
    end function

    elemental integer function add_logicals(a, b) result(r)
        logical, intent(in) :: a, b
        r = merge(1, 0, a) + merge(1, 0, b)
    end function

    integer function sum_of_arrays(a, x) result(r)
        type(money_t), intent(in) :: a(:)
        real, intent(in) :: x(:)
        r = sum(a%cents) + nint(sum(x))
    end function

    subroutine check_dummy(n, a)
        integer, intent(in) :: n
        type(money_t), intent(in) :: a(n)
        type(money_t) :: r(n)
        r = a .plus. a
        if (any(r%cents /= 2*a%cents)) error stop 20
    end subroutine

    subroutine check_class(a)
        class(money_t), intent(in) :: a(:)
        integer :: r(size(a))
        r = a .plus. 3
        if (any(r /= [4, 5, 6])) error stop 21
    end subroutine

end module

program operator_type_bound_array_01
    use operator_type_bound_array_01_mod
    implicit none
    type(money_t) :: a(3), b(3), c(3), s, m(2, 2)
    type(money_t), allocatable :: d(:)
    type(money_t), pointer :: p(:)
    type(gold_t) :: g(3)
    integer :: k(3), i

    a = [(money_t(i), i = 1, 3)]
    b = [(money_t(10*i), i = 1, 3)]
    s = money_t(100)

    c = a .plus. b
    if (any(c%cents /= [11, 22, 33])) error stop 1
    c = a .plus. s
    if (any(c%cents /= [101, 102, 103])) error stop 2
    c = s .plus. b
    if (any(c%cents /= [110, 120, 130])) error stop 3
    k = a .plus. 5
    if (any(k /= [6, 7, 8])) error stop 4
    k = a .plus. [1, 2, 3]
    if (any(k /= [2, 4, 6])) error stop 5
    k = [1, 2, 3] .plus. b
    if (any(k /= [1010, 2020, 3030])) error stop 6
    k = 2 .plus. a
    if (any(k /= [2001, 2002, 2003])) error stop 7
    c = .neg. a
    if (any(c%cents /= [-1, -2, -3])) error stop 8
    c = (.neg. a(3:1:-1)) .plus. b
    if (any(c%cents /= [7, 18, 29])) error stop 9

    allocate(d(3))
    d = a .plus. b
    if (any(d%cents /= [11, 22, 33])) error stop 10
    k = d .plus. 1
    if (any(k /= [12, 23, 34])) error stop 11
    allocate(p(3))
    p = d .plus. d
    k = p .plus. 0
    if (any(k /= [22, 44, 66])) error stop 12
    deallocate(p)

    m = reshape([a, s], [2, 2])
    m = m .plus. m
    if (any(reshape(m%cents, [4]) /= [2, 4, 6, 200])) error stop 13

    ! The operator is inherited
    g%cents = [7, 8, 9]
    k = g .plus. 1
    if (any(k /= [8, 9, 10])) error stop 14

    ! The procedures of the interface
    if ((.true. .plus. .true.) /= 2) error stop 15
    if (any(([.true., .false.] .plus. .false.) /= [1, 0])) error stop 16
    if ((a .plus. [0.5, 0.5]) /= 7) error stop 17

    ! Scalars
    s = s .plus. a(2)
    if (s%cents /= 102) error stop 18
    if ((3 .plus. s) /= 3102) error stop 19

    call check_dummy(3, a)
    call check_class(a)
    print *, "ok"
end program
