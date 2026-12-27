! A procedure copies its explicit-shape VALUE dummy argument, also if only the
! procedure knows its size, and does not write to a constant
module value_attribute_18_mod
    use iso_c_binding, only: c_char, c_int
    implicit none
    type :: t
        integer :: n = 0
    end type
    type(t), parameter :: constant(2) = [t(1), t(2)]
    integer :: size_of_module = 3
    integer :: n_calls = 0
contains
    integer function next()
        n_calls = n_calls + 1
        next = 2 + n_calls
    end function
    subroutine size_of_argument(a, b)
        integer, intent(in) :: b(:)
        character(*), value :: a(size(b))
        if (size(a) /= 3 .or. a(1) /= "a" .or. a(3) /= "c") error stop 1
        a = "x"
    end subroutine
    subroutine size_from_module(a)
        character(*), value :: a(size_of_module)
        if (size(a) /= 3 .or. a(1) /= "a" .or. a(3) /= "c") error stop 2
        a = "x"
    end subroutine
    subroutine size_once(a, n)
        integer, intent(in) :: n
        type(t), value :: a(n)
        if (n /= 3 .or. size(a) /= 3 .or. any(a%n /= [1, 2, 3])) error stop 3
        a%n = 0
    end subroutine
    subroutine other_length(a)
        character(3), value :: a(2)
        if (a(1) /= "abc" .or. a(2) /= "def") error stop 4
        a = "x"
    end subroutine
    subroutine c_characters(a, n) bind(c)
        integer(c_int), value :: n
        character(kind=c_char), value :: a(n)
        if (a(1) /= "a" .or. a(n) /= "c") error stop 5
        a = "x"
    end subroutine
    subroutine optional_arrays(is_present, i, c, x)
        logical, intent(in) :: is_present
        integer, value, optional :: i(3)
        character(*), value, optional :: c(3)
        type(t), value, optional :: x(3)
        if (present(i) .neqv. is_present) error stop 6
        if (present(c) .neqv. is_present) error stop 7
        if (present(x) .neqv. is_present) error stop 8
        if (.not. is_present) return
        if (any(i /= [1, 2, 3]) .or. any(c /= ["a", "b", "c"])) error stop 9
        if (any(x%n /= [1, 2, 3])) error stop 10
        i = 0
        c = "x"
        x%n = 0
    end subroutine
    subroutine forward(is_present, i, c, x)
        logical, intent(in) :: is_present
        integer, intent(in), optional :: i(3)
        character(*), intent(in), optional :: c(*)
        type(t), intent(in), optional :: x(*)
        call optional_arrays(is_present, i, c, x)
    end subroutine
    subroutine large(a, n)
        integer, intent(in) :: n
        real(8), value :: a(n)
        if (nint(a(1)) /= 2 .or. nint(a(n)) /= 2) error stop 11
        a = 0
        if (n > 3) return
        error stop 12
    end subroutine
    subroutine polymorphic(a, n)
        class(t), value :: a
        integer, intent(in) :: n
        if (a%n /= n) error stop 13
        a%n = 0
    end subroutine
    subroutine unlimited(a)
        class(*), value :: a
        select type (a)
        type is (integer)
            if (a /= 5) error stop 14
            a = 0
        type is (character(*))
            if (a /= "ab") error stop 15
            a = "x"
        class default
            error stop 16
        end select
    end subroutine
    elemental subroutine put(b, a)
        type(t), intent(inout) :: b
        class(t), value :: a
        b%n = a%n
        a%n = 0
    end subroutine
    subroutine from_assumed_size(c, long, x)
        character(*), intent(in) :: c(*), long(*)
        type(t), intent(in) :: x(2, *)
        call size_of_argument(c, [1, 2, 3])
        call size_from_module(c)
        call size_once(x, next())
        if (n_calls /= 1) error stop 17
        call other_length(long)
        call c_characters(c, 3)
        call forward(.true., [1, 2, 3], c, x)
    end subroutine
end module

program value_attribute_18
    use value_attribute_18_mod
    implicit none
    character(1) :: c(3) = ["a", "b", "c"]
    character(2) :: long(3) = ["ab", "cd", "ef"]
    type(t) :: x(3), y(4)
    real(8), allocatable :: r(:)
    integer :: i

    x%n = [1, 2, 3]
    call from_assumed_size(c, long, x)
    call forward(.false.)
    call c_characters(c, 3)
    if (any(c /= ["a", "b", "c"])) error stop 18
    if (any(long /= ["ab", "cd", "ef"])) error stop 19
    if (any(x%n /= [1, 2, 3])) error stop 20
    allocate(r(3000000)) ! too large for the stack
    r = 2
    call large(r, size(r))
    if (nint(sum(r)) /= 6000000) error stop 21
    do i = 1, 2
        call polymorphic(constant(1), 1)
        call polymorphic(constant(i), i)
        call unlimited(5)
        call unlimited("ab")
    end do
    y%n = [1, 2, 3, 4]
    call put(y(2:4), y(1:3)) ! in array element order
    if (any(y%n /= 1)) error stop 22
    y%n = [1, 2, 3, 4]
    call put(y(2:4), (y(1:3)))
    if (any(y%n /= [1, 1, 2, 3])) error stop 23
end program
