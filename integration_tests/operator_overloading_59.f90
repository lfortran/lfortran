module operator_overloading_59_mod
    implicit none
    private

    type, public :: my_string
        character(len=:), allocatable :: raw
    contains
        procedure, pass(lhs) :: str_eq_str
        procedure, pass(lhs) :: str_eq_char
        procedure, pass(rhs) :: char_eq_str
        generic, public :: operator(==) => str_eq_str, str_eq_char, char_eq_str

        procedure, pass(lhs) :: str_neq_char
        procedure, pass(rhs) :: char_neq_str
        generic, public :: operator(/=) => str_neq_char, char_neq_str

        procedure, pass(rhs) :: char_lt_str
        generic, public :: operator(<) => char_lt_str
    end type

    type, public :: my_iter
        integer :: idx = 0
    end type

    type, public :: type_a
        integer :: val = 0
    contains
        procedure, pass(lhs) :: a_eq_a
        generic, public :: operator(==) => a_eq_a
    end type

    type, public :: type_b
        integer :: val = 0
    contains
        procedure, pass(rhs) :: a_eq_b
        generic, public :: operator(==) => a_eq_b
    end type

    public :: operator(==)
    interface operator(==)
        module procedure iter_eq
    end interface

    public :: operator(/=)
    interface operator(/=)
        module procedure iter_neq
    end interface

    public :: operator(<)
    interface operator(<)
        module procedure iter_lt
    end interface

contains

    elemental logical function str_eq_str(lhs, rhs) result(res)
        class(my_string), intent(in) :: lhs
        type(my_string), intent(in) :: rhs
        res = (lhs%raw == rhs%raw)
    end function

    elemental logical function str_eq_char(lhs, rhs) result(res)
        class(my_string), intent(in) :: lhs
        character(len=*), intent(in) :: rhs
        res = (lhs%raw == rhs)
    end function

    elemental logical function char_eq_str(lhs, rhs) result(res)
        character(len=*), intent(in) :: lhs
        class(my_string), intent(in) :: rhs
        res = (lhs == rhs%raw)
    end function

    elemental logical function str_neq_char(lhs, rhs) result(res)
        class(my_string), intent(in) :: lhs
        character(len=*), intent(in) :: rhs
        res = .not. (lhs == rhs)
    end function

    elemental logical function char_neq_str(lhs, rhs) result(res)
        character(len=*), intent(in) :: lhs
        class(my_string), intent(in) :: rhs
        res = .not. (lhs == rhs)
    end function

    elemental logical function char_lt_str(lhs, rhs) result(res)
        character(len=*), intent(in) :: lhs
        class(my_string), intent(in) :: rhs
        res = (lhs < rhs%raw)
    end function

    elemental logical function iter_eq(lhs, rhs) result(res)
        type(my_iter), intent(in) :: lhs, rhs
        res = (lhs%idx == rhs%idx)
    end function

    elemental logical function iter_neq(lhs, rhs) result(res)
        type(my_iter), intent(in) :: lhs, rhs
        res = (lhs%idx /= rhs%idx)
    end function

    elemental logical function iter_lt(lhs, rhs) result(res)
        type(my_iter), intent(in) :: lhs, rhs
        res = (lhs%idx < rhs%idx)
    end function

    elemental logical function a_eq_a(lhs, rhs) result(res)
        class(type_a), intent(in) :: lhs
        type(type_a), intent(in) :: rhs
        res = (lhs%val == rhs%val)
    end function

    elemental logical function a_eq_b(lhs, rhs) result(res)
        type(type_a), intent(in) :: lhs
        class(type_b), intent(in) :: rhs
        res = (lhs%val == rhs%val)
    end function

end module

program operator_overloading_59
    use operator_overloading_59_mod
    implicit none

    type(my_string) :: s1, s2
    type(my_iter) :: i1, i2
    type(type_a) :: a1, a2
    type(type_b) :: b1, b2

    s1%raw = "hello"
    s2%raw = "hello"
    if (.not. (s1 == s2)) error stop 1
    if (.not. (s1 == "hello")) error stop 2
    if (.not. ("hello" == s1)) error stop 3
    if ("world" == s1) error stop 4
    if ("hello" /= s1) error stop 5
    if (.not. ("world" /= s1)) error stop 6
    if (s1 /= "hello") error stop 7
    if (.not. (s1 /= "world")) error stop 8
    if (.not. ("abc" < s1)) error stop 9
    if ("zzz" < s1) error stop 10

    i1%idx = 3
    i2%idx = 3
    if (.not. (i1 == i2)) error stop 11
    if (i1 /= i2) error stop 12
    i2%idx = 5
    if (.not. (i1 < i2)) error stop 13

    a1%val = 42
    a2%val = 42
    b1%val = 42
    b2%val = 7
    if (.not. (a1 == a2)) error stop 14
    if (.not. (a1 == b1)) error stop 15
    if (a1 == b2) error stop 16

    print *, "ok"
end program
