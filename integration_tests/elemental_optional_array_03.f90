! Absent optional arrays in elemental calls: functions and subroutines, any
! position, optional and absent dummy, pointer and allocatable arguments.
module elemental_optional_array_03_m
    implicit none
    type :: acc_t
        integer :: v = 0
    contains
        procedure :: add => acc_add
        procedure :: get => acc_get
    end type
    integer :: calls = 0
contains
    ! a: 1, b: 10, c: 100, s: 1000
    elemental integer function f(a, x, b, s, c) result(r)
        integer, intent(in), optional :: a, b, s, c
        integer, intent(in) :: x
        r = x
        if (present(a)) r = r + a
        if (present(b)) r = r + 10*b
        if (present(c)) r = r + 100*c
        if (present(s)) r = r + 1000*s
    end function

    elemental subroutine sub(a, x, b, s, c)
        integer, intent(in), optional :: a, b, s, c
        integer, intent(inout) :: x
        x = f(a, x, b, s, c)
    end subroutine

    impure elemental subroutine count_calls(a, x, n)
        integer, intent(in), optional :: a
        integer, intent(in) :: x
        integer, intent(inout) :: n
        n = x
        if (present(a)) n = n + a
        calls = calls + 1
    end subroutine

    elemental subroutine out(a, x, r)
        integer, intent(in), optional :: a
        integer, intent(in) :: x
        integer, intent(out), optional :: r
        if (present(r)) then
            r = x
            if (present(a)) r = r + a
        end if
    end subroutine

    elemental subroutine acc_add(this, a, b)
        class(acc_t), intent(inout) :: this
        integer, intent(in), optional :: a, b
        this%v = this%v + 1
        if (present(a)) this%v = this%v + 10*a
        if (present(b)) this%v = this%v + 100*b
    end subroutine

    elemental integer function acc_get(this, a) result(r)
        class(acc_t), intent(in) :: this
        integer, intent(in), optional :: a
        r = this%v
        if (present(a)) r = r + a
    end function

    subroutine shapes(x, e, a, b, s, c)
        integer, intent(in) :: x(:), e
        integer, intent(in), optional :: a(:), b(:), s, c(:)
        integer :: y(size(x)), z(size(x))
        y = f(a, x, b, s, c)
        if (any(y /= x + e)) error stop 1
        z = x
        call sub(a, z, b, s, c)
        if (any(z /= y)) error stop 2
        z = 2*f(a, x, b, s, c) + 1
        if (any(z /= 2*y + 1)) error stop 3
        if (sum(f(a, x, b, s, c)) /= sum(y)) error stop 4
        z = f(a, f(a, x, b, s, c), b, s, c)
        if (any(z /= x + 2*e)) error stop 5
    end subroutine

    ! Sections of the arguments
    subroutine sections(x, a, b)
        integer, intent(in) :: x(:)
        integer, intent(in), optional :: a(:), b(:)
        integer :: y(size(x))
        y = x
        call sub(a, y(2:3), b)
        if (y(1) /= x(1) .or. y(4) /= x(4)) error stop 6
        if (any(y(2:3) /= f(a, x(2:3), b))) error stop 7
        y = x
        call sub(a, y(4:1:-3), b)
        if (any(y(2:3) /= x(2:3))) error stop 8
        if (any(y(4:1:-3) /= f(a, x(4:1:-3), b))) error stop 9
    end subroutine

    subroutine pointers(x, a, b)
        integer, intent(in) :: x(:)
        integer, pointer, optional, intent(in) :: a(:)
        integer, allocatable, optional, intent(in) :: b(:)
        integer :: y(size(x))
        y = x
        call sub(a, y, b)
        if (present(a) .and. present(b)) then
            if (any(y /= f(a, x, b))) error stop 11
        else
            if (any(y /= x)) error stop 12
        end if
        if (any(f(a, x, b) /= y)) error stop 13
    end subroutine

end module

program elemental_optional_array_03
    use elemental_optional_array_03_m
    implicit none
    integer :: x(4) = [1, 2, 3, 4], o(4) = 1, z(4), n(4)
    integer :: x2(2, 3) = reshape([1, 2, 3, 4, 5, 6], [2, 3]), z2(2, 3)
    integer, pointer :: p(:), p2(:, :)
    integer, allocatable :: al(:)
    type(acc_t) :: acc(4)

    ! Any subset of the optional arguments
    call shapes(x, 0)
    call shapes(x, 1, o)
    call shapes(x, 10, b=o)
    call shapes(x, 100, c=o)
    call shapes(x, 1000, s=1)
    call shapes(x, 11, o, o)
    call shapes(x, 101, a=o, c=o)
    call shapes(x, 1100, s=1, c=o)
    call shapes(x, 1111, o, o, 1, o)
    call shapes(x(4:1:-1), 1111, o, o, 1, o)
    call shapes(x(4:1:-1), 0)

    call sections(x)
    call sections(x, o(1:2))
    call sections(x, b=o(1:2))
    call sections(x, o(1:4:3), o(2:3))

    ! Disassociated pointers and unallocated arrays are absent
    nullify(p, p2)
    call pointers(x)
    call sub(p, x2(1, :))
    if (any(x2 /= reshape([1, 2, 3, 4, 5, 6], [2, 3]))) error stop 21
    z = f(p, x, al)
    if (any(z /= x)) error stop 22
    z = x
    call sub(p, z, al)
    if (any(z /= x)) error stop 23
    z2 = f(p2, x2)
    if (any(z2 /= x2)) error stop 24
    call sub(p2, z2, s=2)
    if (any(z2 /= x2 + 2000)) error stop 25
    allocate(p(4), al(4))
    p = 1
    al = 1
    call pointers(x, p, al)
    z = f(p, x, al)
    if (any(z /= x + 11)) error stop 26
    call sub(p, z, al)
    if (any(z /= x + 22)) error stop 27
    deallocate(p, al)

    ! Impure: one call for each element
    call count_calls(p, x, n)
    if (calls /= 4 .or. any(n /= x)) error stop 31
    call out(p, x, z)
    if (any(z /= x)) error stop 32

    ! Type-bound procedures
    call acc%add(p, al)
    if (any(acc%v /= 1)) error stop 41
    call acc%add(b=x)
    if (any(acc%v /= 2 + 100*x)) error stop 42
    call acc%add(x)
    if (any(acc%v /= 3 + 110*x)) error stop 43
    z = acc%get(p)
    if (any(z /= 3 + 110*x)) error stop 44
    z = acc%get(x)
    if (any(z /= 3 + 111*x)) error stop 45
    print *, "ok"
end program
