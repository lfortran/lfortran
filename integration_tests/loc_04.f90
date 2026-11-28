module loc_04_mod
    implicit none

    type :: loc_04_base
        integer :: id = 0
        real(8) :: x = 0
    contains
        procedure :: where_am_i
    end type

    type, extends(loc_04_base) :: loc_04_child
        integer :: extra = 0
    end type
contains
    function where_am_i(self) result(r)
        class(loc_04_base), intent(in) :: self
        integer(8) :: r
        r = loc(self)
    end function

    ! a class dummy: the address of the object, not of the class wrapper
    subroutine cls(o, addr)
        class(loc_04_base), intent(in) :: o
        integer(8), intent(in) :: addr
        if (loc(o) /= addr) error stop 31
        if (loc(o%id) /= addr) error stop 32
        if (loc(o%x) - addr /= 8) error stop 33
        select type (o)
        type is (loc_04_child)
            if (loc(o) /= addr) error stop 34
            if (loc(o%extra) <= addr) error stop 35
        type is (loc_04_base)
            if (loc(o) /= addr) error stop 36
            if (loc(o%id) /= addr) error stop 37
        end select
        select type (q => o)
        class is (loc_04_base)
            if (loc(q) /= addr) error stop 38
        end select
        select type (o)
        class is (loc_04_base)
            if (loc(o) /= addr) error stop 39
        end select
    end subroutine

    subroutine cls_elem(o, addr)
        class(loc_04_base), intent(in) :: o(:)
        integer(8), intent(in) :: addr
        if (loc(o(1)) /= addr) error stop 41
        if (loc(o(2)%id) /= loc(o(2))) error stop 42
    end subroutine

    ! a class(*) dummy inside select type
    subroutine star(u, addr)
        class(*), intent(in) :: u
        integer(8), intent(in) :: addr
        select type (u)
        type is (integer)
            if (loc(u) /= addr) error stop 51
        type is (real(8))
            if (loc(u) /= addr) error stop 52
        type is (character(len=*))
            if (loc(u) /= addr) error stop 53
        type is (loc_04_base)
            if (loc(u) /= addr) error stop 54
        class default
            error stop 55
        end select
    end subroutine

    subroutine star_arr(u, addr)
        class(*), intent(in) :: u(:)
        integer(8), intent(in) :: addr
        select type (u)
        type is (integer)
            if (loc(u) /= addr) error stop 56
            if (loc(u(2)) - addr /= 4) error stop 57
        class default
            error stop 58
        end select
    end subroutine
end module

program loc_04
    use loc_04_mod
    implicit none
    type(loc_04_base), target :: b, bs(3)
    type(loc_04_child) :: c
    class(loc_04_base), allocatable :: poly
    class(loc_04_base), pointer :: pp
    integer, target :: i, v(4)
    real(8) :: r
    character(len=4) :: s

    i = 1
    v = 0
    r = 2
    s = "abcd"

    ! the passed object of a type-bound procedure
    if (b%where_am_i() /= loc(b)) error stop 1
    if (bs(2)%where_am_i() /= loc(bs(2))) error stop 2
    if (c%where_am_i() /= loc(c)) error stop 3

    call cls(b, loc(b))
    call cls(c, loc(c))
    call cls_elem(bs, loc(bs))
    call star(i, loc(i))
    call star(r, loc(r))
    call star(s, loc(s))
    call star(b, loc(b))
    call star_arr(v, loc(v))

    ! a class allocatable and a class pointer
    allocate(loc_04_child :: poly)
    if (poly%where_am_i() /= loc(poly)) error stop 4
    if (loc(poly%id) /= loc(poly)) error stop 5
    if (loc(poly%x) - loc(poly) /= 8) error stop 6
    call cls(poly, loc(poly))
    pp => b
    if (loc(pp) /= loc(b)) error stop 7
    if (loc(pp%x) /= loc(b%x)) error stop 8
    pp => bs(2)
    if (loc(pp) /= loc(bs(2))) error stop 9

    ! the result of a pointer function is the address of its target
    if (loc(ptr_to(i)) /= loc(i)) error stop 10
    if (loc(ptr_to(v(3))) /= loc(v(3))) error stop 11

    print *, "OK"
contains
    function ptr_to(t) result(p)
        integer, intent(in), target :: t
        integer, pointer :: p
        p => t
    end function
end program
