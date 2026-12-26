! Each reference to an elemental procedure for an element has its own copy of a
! scalar passed to a polymorphic VALUE dummy argument
module value_attribute_14_mod
    implicit none
    type :: t
        integer :: n = 1
    contains
        procedure :: bump
    end type
    type, extends(t) :: t2
        integer, allocatable :: q(:)
    end type
    type :: node
        integer :: v = 0
        type(node), pointer :: next => null()
    end type
contains
    elemental subroutine bump(self, i)
        class(t), intent(inout) :: self
        integer, intent(in) :: i
        self%n = self%n + i
    end subroutine
    elemental integer function add(a, i)
        class(t), value :: a
        integer, intent(in) :: i
        a%n = a%n + i
        add = a%n
    end function
    elemental integer function add_in_constructs(a, i)
        class(t), value :: a
        integer, intent(in) :: i
        block
            integer :: k
            k = i
            a%n = a%n + k
        end block
        associate (n => a%n)
            n = n + 1
        end associate
        call a%bump(1)
        add_in_constructs = a%n
    end function
    impure elemental integer function add_extended(a, i)
        class(t), value :: a
        integer, intent(in) :: i
        add_extended = 0
        if (i == 2) return
        select type (a)
        type is (t2)
            a%q = a%q + i
            add_extended = sum(a%q)
        class default
            a%n = -1
        end select
    end function
    elemental integer function add_unlimited(a, i)
        class(*), value :: a
        integer, intent(in) :: i
        add_unlimited = 0
        select type (a)
        type is (integer)
            a = a + i
            add_unlimited = a
        type is (character(*))
            a(i:i) = "z"
            add_unlimited = index(a, "z")
        end select
    end function
    elemental integer function add_optional(i, a)
        integer, intent(in) :: i
        class(t), value, optional :: a
        add_optional = i
        if (present(a)) then
            a%n = a%n + i
            add_optional = a%n
        end if
    end function
    elemental integer function forward(i, a)
        integer, intent(in) :: i
        class(t), value, optional :: a
        if (present(a)) a%n = a%n + 1
        forward = add_optional(i, a)
    end function
    ! The extents of `w` and of the section depend on the dummy argument
    elemental integer function extents(a, i)
        class(t), value :: a
        integer, intent(in) :: i
        integer :: w(a%n)
        a%n = a%n - i
        w = i
        w(1:a%n) = 0
        extents = sum(w) + 100*size(w(1:a%n))
    end function
    ! The derived types that the procedure declares stay with its statements
    impure elemental integer function local_types(a, i)
        class(t), value :: a
        integer, intent(in) :: i
        type :: pair
            integer :: s = 2
        end type
        type(pair) :: l
        a%n = a%n + i
        block
            type :: inner
                integer :: s = 3
            end type
            type(inner) :: k
            l%s = l%s + k%s
        end block
        local_types = a%n + l%s
    end function
    ! The type has the name of the host procedure
    elemental integer function host(a, i)
        class(t), value :: a
        integer, intent(in) :: i
        host = internal(a, i)
    contains
        elemental integer function internal(a, i)
            class(t), value :: a
            integer, intent(in) :: i
            type :: host
                integer :: s = 1
            end type
            type(host) :: l
            a%n = a%n + i
            internal = a%n + l%s
        end function
    end function
    ! The sum of the values after `a` in the list, and `i`
    elemental integer function sum_after(a, i)
        class(node), value :: a
        integer, intent(in) :: i
        sum_after = i
        do while (associated(a%next))
            sum_after = sum_after + a%next%v
            a%next => a%next%next
        end do
    end function
    ! The extents in the BLOCK construct and in the internal procedure use the
    ! new value of the dummy argument, and the length of `c` its first one
    impure elemental integer function inner_extents(a, i)
        class(t), value :: a
        integer, intent(in) :: i
        character(a%n) :: c
        a%n = i
        block
            integer :: w(a%n)
            character(a%n) :: d
            w = 1
            inner_extents = sum(w) + 10*len(d) + 100*sum(ones()) + 1000*len(c)
        end block
    contains
        function ones()
            integer :: ones(a%n)
            ones = 1
        end function
    end function
    elemental integer function shift(a, i)
        class(t2), value, target :: a
        integer, intent(in) :: i
        integer, pointer :: p(:)
        p => a%q
        p(2:4) = a%q(1:3)*i
        shift = a%q(1) + 10*a%q(2) + 100*a%q(3) + 1000*a%q(4)
    end function
    elemental integer function status(a, i)
        class(t), value :: a
        integer, intent(in) :: i
        integer, allocatable :: w(:)
        allocate(w(i), stat=a%n)
        status = a%n + size(w)
        a%n = 5
    end function
    elemental subroutine accumulate(a, r)
        class(t), value :: a
        integer, intent(inout) :: r
        a%n = a%n + r
        r = a%n
    end subroutine
end module

program value_attribute_14
    use value_attribute_14_mod
    implicit none
    type(t) :: x, y(3)
    type(t2) :: z
    class(t), allocatable :: c
    type(node), target :: list(3)
    integer :: b(3), i
    x%n = 10
    y%n = [1, 2, 3]
    if (any(add(x, [1, 2, 3]) /= [11, 12, 13])) error stop 1
    if (any(add((x), [1, 2, 3]) /= [11, 12, 13])) error stop 2
    if (any(add(t(10), [1, 2, 3]) /= [11, 12, 13])) error stop 3
    if (any(add(y(2), [1, 2, 3]) /= [3, 4, 5])) error stop 4
    if (any(add(y, [1, 2, 3]) /= [2, 4, 6])) error stop 5
    if (any(y%n /= [1, 2, 3])) error stop 6
    if (any(add_in_constructs(x, [1, 2, 3]) /= [13, 14, 15])) error stop 7
    allocate(z%q(2))
    z%q = [1, 2]
    if (any(add_extended(z, [1, 2, 3]) /= [5, 0, 9])) error stop 8
    if (any(z%q /= [1, 2])) error stop 9
    i = 10
    if (any(add_unlimited(i, [1, 2, 3]) /= [11, 12, 13])) error stop 10
    if (any(add_unlimited("abc", [1, 2, 3]) /= [1, 2, 3])) error stop 11
    if (i /= 10) error stop 12
    if (any(add_optional([1, 2, 3], x) /= [11, 12, 13])) error stop 13
    if (any(add_optional([1, 2, 3], c) /= [1, 2, 3])) error stop 14
    if (any(forward([1, 2, 3], x) /= [12, 13, 14])) error stop 15
    if (any(forward([1, 2, 3]) /= [1, 2, 3])) error stop 16
    if (any(extents(x, [1, 2, 3]) /= [901, 804, 709])) error stop 17
    if (any(inner_extents(x, [1, 2, 3]) /= [10111, 10222, 10333])) error stop 21
    if (inner_extents(x, 4) /= 10444) error stop 22
    deallocate(z%q)
    allocate(z%q(4))
    z%q = [1, 2, 3, 4]
    if (any(shift(z, [1, 2]) /= [3211, 6421])) error stop 23
    if (any(z%q /= [1, 2, 3, 4])) error stop 24
    if (any(status(x, [1, 2, 3]) /= [1, 2, 3])) error stop 25
    if (any(host(x, [1, 2, 3]) /= [12, 13, 14])) error stop 29
    if (any(local_types(x, [1, 2, 3]) /= [16, 17, 18])) error stop 26
    list%v = [1, 20, 300]
    list(1)%next => list(2)
    list(2)%next => list(3)
    if (any(sum_after(list(1), [1, 2, 3]) /= [321, 322, 323])) error stop 27
    if (.not. associated(list(1)%next, list(2))) error stop 28
    b = [1, 2, 3]
    call accumulate(x, b)
    if (any(b /= [11, 12, 13])) error stop 18
    allocate(c)
    c%n = 20
    if (any(add(c, [1, 2, 3]) /= [21, 22, 23])) error stop 19
    if (c%n /= 20 .or. x%n /= 10) error stop 20
end program
