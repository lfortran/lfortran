! An assumed-length or polymorphic dummy argument with the VALUE attribute is a copy
module value_attribute_11_mod
    implicit none
    type :: t
        integer :: n = 1
    end type
    type, extends(t) :: t2
        integer :: m = 2
    end type
    character(4) :: c = "abcd"
    type(t2) :: x
    integer :: k = 1
contains
    subroutine assumed(a, expected)
        character(*), value :: a
        character(*), intent(in) :: expected
        c = "!!!!"
        if (len(a) /= len(expected)) error stop 2
        if (a /= expected) error stop 3
        a = "zzzz"
    end subroutine
    subroutine class_t(a)
        class(t), value :: a
        x%n = 77
        if (a%n /= 1) error stop 5
        a%n = 5
        select type (a)
        type is (t2)
            if (a%m /= 2) error stop 6
        class default
            error stop 7
        end select
    end subroutine
    subroutine unlimited(a)
        class(*), value :: a
        k = 9
        select type (a)
        type is (integer)
            if (a /= 1) error stop 8
            a = 8
        class default
            error stop 9
        end select
    end subroutine
end module

program value_attribute_11
    use value_attribute_11_mod
    implicit none
    call assumed(c, "abcd")
    if (c /= "!!!!") error stop 12
    c = "abcd"
    call assumed(c(2:3), "bc")
    if (c /= "!!!!") error stop 13
    call class_t(x)
    if (x%n /= 77) error stop 16
    x%n = 1
    call class_t((x))
    if (x%n /= 77) error stop 17
    call unlimited(k)
    if (k /= 9) error stop 18
    k = 1
    call unlimited((k))
    if (k /= 9) error stop 19
end program
