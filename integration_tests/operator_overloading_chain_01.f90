! Long chains and deep nesting of operators with intrinsic names that a module
! defines. The compile time must grow linearly with the number of operations.
module operator_overloading_chain_01_mod
    implicit none

    type :: val_t
        integer :: v = 0
    end type

    type :: text_t
        character(120) :: s = ""
        integer :: n = 0
    end type

    interface operator(+)
        module procedure add_vals
    end interface
    interface operator(-)
        module procedure sub_vals, neg_val
    end interface
    interface operator(*)
        module procedure mul_vals
    end interface
    interface operator(//)
        module procedure cat_text, cat_text_char
    end interface
    interface operator(<)
        module procedure pick_less
    end interface
    interface operator(.and.)
        module procedure and_vals
    end interface

contains

    pure function add_vals(a, b) result(r)
        type(val_t), intent(in) :: a, b
        type(val_t) :: r
        r%v = a%v + b%v
    end function

    pure function sub_vals(a, b) result(r)
        type(val_t), intent(in) :: a, b
        type(val_t) :: r
        r%v = a%v - b%v
    end function

    pure function neg_val(a) result(r)
        type(val_t), intent(in) :: a
        type(val_t) :: r
        r%v = -a%v
    end function

    pure function mul_vals(a, b) result(r)
        type(val_t), intent(in) :: a, b
        type(val_t) :: r
        r%v = modulo(a%v*b%v, 10007)
    end function

    pure function and_vals(a, b) result(r)
        type(val_t), intent(in) :: a, b
        type(val_t) :: r
        r%v = iand(a%v, b%v)
    end function

    ! The smaller one, so that it can be chained
    pure function pick_less(a, b) result(r)
        type(val_t), intent(in) :: a, b
        type(val_t) :: r
        r%v = min(a%v, b%v)
    end function

    pure function cat_text(a, b) result(r)
        type(text_t), intent(in) :: a, b
        type(text_t) :: r
        r%s = a%s(1:a%n) // b%s(1:b%n)
        r%n = a%n + b%n
    end function

    pure function cat_text_char(a, b) result(r)
        type(text_t), intent(in) :: a
        character(*), intent(in) :: b
        type(text_t) :: r
        r%s = a%s(1:a%n) // b
        r%n = a%n + len(b)
    end function

end module

program operator_overloading_chain_01
    use operator_overloading_chain_01_mod
    implicit none
    type(val_t) :: a, b, r
    type(text_t) :: t, u

    a%v = 2
    b%v = 3
    r = a + b + a + b + a + b + a + b + a + b + a + b + a + b + a + b &
        + a + b + a + b + a + b + a + b + a + b + a + b + a + b + a + b &
        + a + b + a + b + a + b + a + b + a + b + a + b + a + b + a + b
    if (r%v /= 120) error stop 1

    r = a * (b + a * (b + a * (b + a * (b + a * (b + a * (b + a * (b + a * (b + &
        a * (b + a * (b + a * (b + a * (b + a * (b + a * (b + a * (b + a * (b + &
        a * (b + a * (b + a * (b + a * (b + a * (b + a * (b + a * (b + a * (b + a &
        ))))))))))))))))))))))))
    if (r%v /= nested(24)) error stop 2

    r = (a < b) .and. b .and. b .and. (b < a) .and. b .and. b .and. b &
        .and. b .and. b .and. b .and. b .and. b .and. b .and. b .and. b &
        .and. b .and. b .and. b .and. b .and. b .and. b .and. b .and. b
    if (r%v /= 2) error stop 3

    r = -(-(-(-(-(-(-(-(-(-(-(-(-(-(&
        -(-(-(-(-(-(-(-(-(-(-(-(-(-(-a))))))))))))))))))))))))))))
    if (r%v /= -2) error stop 4

    t = text_t("ab", 2)
    u = t // "1" // t // "2" // t // "3" // t // "4" // t // "5" // t // "6" &
        // t // "7" // t // "8" // t // "9" // t // "a" // t // "b" // t // "c" &
        // t // "d" // t // "e" // t // "f" // t // "g" // t // "h" // t // "."
    if (u%n /= 54) error stop 5
    if (u%s(1:9) /= "ab1ab2ab3") error stop 6
    if (u%s(49:54) /= "abhab.") error stop 7
    print *, "ok"

contains

    ! The same expression as above with `n` products, evaluated by a loop
    integer function nested(n) result(v)
        integer, intent(in) :: n
        integer :: i
        v = a%v
        do i = 1, n
            v = modulo(a%v*(b%v + v), 10007)
        end do
    end function
end program
