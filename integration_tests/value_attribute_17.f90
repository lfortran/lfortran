! Arrays that a caller copies for a VALUE dummy argument: constants, assumed-size,
! explicit-shape polymorphic and assumed-rank arrays
module value_attribute_17_mod
    use iso_c_binding, only: c_char, c_int
    implicit none
    type :: t
        integer :: n = 0
    end type
    type, extends(t) :: t2
        integer :: m = 5
        character(:), allocatable :: s
    end type
    character(3), parameter :: names(2) = ["foo", "bar"]
contains
    subroutine assumed_shape(a)
        character(*), value :: a(:)
        if (any(a /= ["foo", "bar"])) error stop 1
        a = "x"
    end subroutine
    subroutine explicit_shape(a, n)
        integer, intent(in) :: n
        character(3), value :: a(n)
        if (any(a /= ["foo", "bar"])) error stop 2
        a = "x"
    end subroutine
    subroutine letters(a, n)
        integer, intent(in) :: n
        character(1), value :: a(n)
        if (n /= 3 .or. a(1) /= "b" .or. a(n) /= "d") error stop 3
        a = "x"
    end subroutine
    subroutine letter_matrix(a)
        character(*), value :: a(2, 2)
        if (a(1, 1) /= "a" .or. a(2, 2) /= "d") error stop 4
        a = "x"
    end subroutine
    subroutine numbers(a, n, m) bind(c)
        integer(c_int), value :: n, m
        integer(c_int), value :: a(n, m)
        if (a(1, 1) /= 1 .or. a(2, 1) /= 2 .or. a(3, 3) /= 9) error stop 5
        a = 0
    end subroutine
    subroutine five_types(a)
        type(t), value :: a(5)
        if (any(a%n /= [1, 2, 3, 4, 5])) error stop 6
        a%n = 0
    end subroutine
    subroutine from_assumed_size(c, x, y, z, n)
        character(*), intent(in) :: c(2:*)
        character(kind=c_char), intent(in) :: z(2, *)
        integer, intent(in) :: n
        integer, intent(in) :: x(-1:n - 2, 0:*)
        type(t), intent(in) :: y(2, *)
        call letters(c, n)
        call letter_matrix(z)
        call numbers(x, n, n)
        call five_types(y)
    end subroutine
    subroutine check(a, n)
        class(t), intent(in) :: a(:)
        integer, intent(in) :: n
        if (size(a) /= 3) error stop 7
        select type (a)
        type is (t2)
            if (any(a%n /= [1, 2, 3]) .or. any(a%m /= 5)) error stop 8
            if (a(1)%s /= "abc" .or. a(3)%s /= "f") error stop 9
        class default
            error stop 10
        end select
    end subroutine
    subroutine check_value(a, n)
        class(t), value :: a(:)
        integer, intent(in) :: n
        call check(a, n)
        a%n = 0
    end subroutine
    subroutine polymorphic(a, b, n)
        integer, intent(in) :: n
        class(t), intent(in) :: a(n), b(3)
        call check((a), n)
        call check((b), n)
        call check_value(a, n)
        call check_value(b, n)
        call check(a, n)
    end subroutine
    subroutine assumed_rank(a)
        class(t), intent(in) :: a(..)
        select rank (a)
        rank (1)
            call check((a), 3)
            call check_value(a, 3)
            call check(a, 3)
        end select
    end subroutine
end module

program value_attribute_17
    use value_attribute_17_mod
    implicit none
    character(1) :: c(4) = ["a", "b", "c", "d"]
    integer :: x(9) = [1, 2, 3, 4, 5, 6, 7, 8, 9]
    type(t) :: y(6)
    type(t2) :: z(3)

    call assumed_shape(names)
    call explicit_shape(names, 2)
    y%n = [1, 2, 3, 4, 5, 6]
    call from_assumed_size(c(2:), x, y, c, 3)
    if (any(c /= ["a", "b", "c", "d"])) error stop 11
    if (any(x /= [1, 2, 3, 4, 5, 6, 7, 8, 9])) error stop 12
    if (any(y%n /= [1, 2, 3, 4, 5, 6])) error stop 13
    z%n = [1, 2, 3]
    z(1)%s = "abc"
    z(2)%s = "de"
    z(3)%s = "f"
    call polymorphic(z, z, 3)
    call assumed_rank(z)
end program
