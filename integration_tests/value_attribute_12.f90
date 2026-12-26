! An array dummy argument with the VALUE attribute is a copy, as is an optional
! polymorphic one, which is absent if the actual argument is
module value_attribute_12_mod
    implicit none
    type :: t
        integer :: n = 1
    end type
    type, extends(t) :: t2
        integer :: m = 2
    end type
    integer :: g(6)
    integer, parameter :: constant(2) = [3, 4]
    type(t), parameter :: constant_t(2) = [t(3), t(4)]
contains
    subroutine integers(a)
        integer, value :: a(:)
        a = 7
        if (any(a /= 7)) error stop 1
    end subroutine
    subroutine types(a)
        type(t), value :: a(:)
        a%n = 7
        if (any(a%n /= 7)) error stop 2
    end subroutine
    subroutine explicit_shape(a, n)
        integer, intent(in) :: n
        type(t), value :: a(n)
        a%n = 7
        if (any(a%n /= 7)) error stop 3
    end subroutine
    subroutine classes(a)
        class(t), value :: a(:)
        a%n = 7
        if (any(a%n /= 7)) error stop 4
    end subroutine
    subroutine characters(a)
        character(*), value :: a(:)
        a = "zz"
        if (any(a /= "zz")) error stop 5
    end subroutine
    subroutine long_character(a, n)
        character(*), value :: a
        integer, intent(in) :: n
        if (len(a) /= n) error stop 6
        if (a(n:n) /= "a") error stop 7
        a(n:n) = "b"
    end subroutine
    subroutine long_optional(a, expected)
        character(100000), value, optional :: a
        logical, intent(in) :: expected
        if (present(a) .neqv. expected) error stop 40
        if (expected) then
            if (a /= "x") error stop 41
        end if
    end subroutine
    subroutine optional_class(a, expected)
        class(t), value, optional :: a
        logical, intent(in) :: expected
        if (present(a) .neqv. expected) error stop 8
        if (present(a)) a%n = 7
    end subroutine
    subroutine optional_integers(a, expected)
        integer, value, optional :: a(:)
        logical, intent(in) :: expected
        if (present(a) .neqv. expected) error stop 9
        if (present(a)) a = 7
    end subroutine
    subroutine optional_unlimited(a, expected)
        class(*), value, optional :: a
        logical, intent(in) :: expected
        if (present(a) .neqv. expected) error stop 22
        if (.not. present(a)) return
        select type (a)
        type is (t2)
            if (a%n /= 1) error stop 23
            a%n = 7
        class default
            error stop 24
        end select
    end subroutine
    subroutine optional_characters(a, expected)
        character(2), value, optional :: a(2)
        logical, intent(in) :: expected
        if (present(a) .neqv. expected) error stop 25
        if (present(a)) a = "zz"
    end subroutine
    integer function optional_types(a) result(r)
        type(t), value, optional :: a(2)
        r = 0
        if (.not. present(a)) return
        r = sum(a%n)
        a%n = 7
    end function
    function optional_characters_function(a) result(r)
        character(2), value, optional :: a(2)
        character(2) :: r
        r = "no"
        if (.not. present(a)) return
        r = a(2)
        a = "zz"
    end function
    subroutine forward_arrays(a, c, u, expected)
        type(t), intent(in), optional :: a(2)
        character(2), intent(in), optional :: c(2)
        class(t), intent(in), optional :: u
        logical, intent(in) :: expected
        integer :: r
        character(2) :: s
        call optional_characters(c, expected)
        call optional_unlimited(u, expected)
        s = optional_characters_function(c)
        if (s /= merge("cd", "no", expected)) error stop 26
        r = optional_types(a)
        if (r /= merge(2, 0, expected)) error stop 27
    end subroutine
    ! Changes the variable that `a` is a copy of
    subroutine change_actual(a, n)
        integer, intent(in) :: n
        integer, value :: a(n)
        g = 10 + g
        a = 0
    end subroutine
    subroutine forward(a, b, expected)
        class(t), optional :: a
        integer, optional :: b(:)
        logical, intent(in) :: expected
        integer :: i
        do i = 1, 2
            call optional_class(a, expected)
            call optional_integers(b, expected)
        end do
    end subroutine
end module

program value_attribute_12
    use value_attribute_12_mod
    implicit none
    integer :: i(3) = [1, 2, 3]
    type(t) :: x(2)
    type(t2) :: y(2), z
    character(2) :: c(2) = ["ab", "cd"]
    character(:), allocatable :: s
    character(100000) :: long = "x"
    class(t), allocatable :: u
    integer, allocatable :: v(:)
    integer, pointer :: p(:)
    character(2), allocatable :: d(:)
    character(2), pointer :: q(:)
    type(t), allocatable :: w(:)
    procedure(change_actual), pointer :: change

    call integers(i)
    call integers(i(1:3:2))
    call integers((i))
    if (any(i /= [1, 2, 3])) error stop 10
    call integers(constant)
    call integers([1, 2])
    if (any(constant /= [3, 4])) error stop 11
    call types(x)
    call explicit_shape(x, 2)
    if (any(x%n /= 1)) error stop 12
    call types(constant_t)
    call explicit_shape(constant_t, 2)
    if (constant_t(1)%n /= 3 .or. constant_t(2)%n /= 4) error stop 13
    call classes(y)
    if (any(y%n /= 1) .or. any(y%m /= 2)) error stop 14
    call characters(c)
    if (any(c /= ["ab", "cd"])) error stop 15

    ! Too long for the stack
    s = repeat("a", 20000000)
    call long_character(s, len(s))
    if (s(len(s):) /= "a") error stop 16

    call optional_class(z, .true.)
    if (z%n /= 1) error stop 17
    call optional_class(expected=.false.)
    call optional_class(u, .false.)
    allocate(t2 :: u)
    call optional_class(u, .true.)
    if (u%n /= 1) error stop 18
    call optional_integers(v, .false.)
    allocate(v(2))
    v = 5
    call optional_integers(v, .true.)
    if (any(v /= 5)) error stop 19
    nullify(p)
    call optional_integers(p, .false.)
    call optional_integers(i, .true.)
    if (any(i /= [1, 2, 3])) error stop 20
    call forward(expected=.false.)
    call forward(z, i, .true.)
    if (z%n /= 1 .or. any(i /= [1, 2, 3])) error stop 21

    ! Absent arguments. GFortran 16 reads the absent character on x86-64.
    call long_optional(expected=.false.)
    call long_optional(long, .true.)
    call optional_unlimited(u, .true.)
    if (u%n /= 1) error stop 28
    deallocate(u)
    call optional_unlimited(u, .false.)
    nullify(q)
    call optional_characters(d, .false.)
    call optional_characters(q, .false.)
    if (optional_types(w) /= 0) error stop 29
    allocate(d(2), w(2))
    d = ["ab", "cd"]
    call optional_characters(d, .true.)
    if (any(d /= ["ab", "cd"])) error stop 30
    if (optional_types(w) /= 2) error stop 31
    if (any(w%n /= 1)) error stop 32
    call forward_arrays(expected=.false.)
    call forward_arrays(x, c, z, .true.)
    if (any(x%n /= 1) .or. any(c /= ["ab", "cd"]) .or. z%n /= 1) error stop 33

    ! The contiguous copy of a section is not copied back
    g = [1, 2, 3, 4, 5, 6]
    call change_actual(g(1:5:2), 3)
    if (any(g /= [11, 12, 13, 14, 15, 16])) error stop 34
    change => change_actual
    call change(g(5:1:-2), 3)
    call change((g(1:5:2)), 3)
    if (any(g /= [31, 32, 33, 34, 35, 36])) error stop 35
end program
