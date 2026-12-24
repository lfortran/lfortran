! An attribute statement may precede the type declaration of the entity that it
! names (F2023 8.6). The dummy arguments have no IMPLICIT NONE, so that the
! implicit typing rules apply to them with --implicit-typing or --std=f23.
module attribute_stmt_01_mod
    type :: t
        integer :: i = 5
    end type
contains
    subroutine optional_scalar(n, o)
        integer, intent(out) :: n
        optional o
        integer o
        n = 0
        if (present(o)) n = o
    end subroutine

    subroutine optional_array(n, o)
        integer, intent(out) :: n
        optional o
        integer o(:)
        n = 0
        if (present(o)) n = sum(o)
    end subroutine

    subroutine optional_dimension(n, o)
        integer, intent(out) :: n
        optional o
        dimension o(2)
        integer o
        n = 0
        if (present(o)) n = sum(o)
    end subroutine

    subroutine dimension_optional(n, o)
        integer, intent(out) :: n
        dimension o(2)
        integer, optional, intent(in) :: o
        n = 0
        if (present(o)) n = sum(o)
    end subroutine

    subroutine optional_string(n, o)
        integer, intent(out) :: n
        optional o
        character(*) o
        n = 0
        if (present(o)) n = len(o)
    end subroutine

    subroutine optional_procedure(n, f)
        integer, intent(out) :: n
        optional f
        interface
            integer function f(i)
                integer, intent(in) :: i
            end function
        end interface
        n = 0
        if (present(f)) n = f(2)
    end subroutine

    subroutine optional_component(n, x)
        integer, intent(out) :: n
        optional x
        type t2
            integer x
        end type
        integer x
        type(t2) :: v
        v = t2(3)
        n = v%x
        if (present(x)) n = n + x
    end subroutine

    subroutine dimension_derived_type(n, o)
        integer, intent(out) :: n
        dimension o(2)
        type(t) o
        n = o(1)%i + o(2)%i
    end subroutine

    subroutine intent_out(o, a)
        intent(out) o, a
        allocatable a
        type(t) o
        integer a(:)
        if (allocated(a)) error stop
    end subroutine

    subroutine pointers(n, o, a)
        integer, intent(out) :: n
        pointer o, a
        integer o, a(:)
        n = o + sum(a)
    end subroutine

    subroutine allocatables(o, a)
        allocatable o, a
        integer o, a(:)
        if (.not. allocated(o)) allocate(o)
        o = size(a)
    end subroutine

    subroutine targets(o)
        target o
        volatile o
        asynchronous o
        integer o
        integer, pointer :: q
        q => o
        q = 8
    end subroutine

    subroutine contiguous_array(n, o)
        integer, intent(out) :: n
        contiguous o
        integer o(:)
        if (.not. is_contiguous(o)) error stop
        n = sum(o)
    end subroutine

    subroutine all_attributes(n, o)
        integer, intent(out) :: n
        optional o
        intent(inout) o
        target o
        volatile o
        dimension o(2)
        integer o
        n = 0
        if (present(o)) then
            n = sum(o)
            o = 0
        end if
    end subroutine

    subroutine in_entry(n)
        integer n
        optional z
        target w
        integer z, w
        n = 1
        return
        entry entry_stmt(n, w, z)
        n = w
        if (present(z)) n = n + z
    end subroutine

    function with_result(o) result(r)
        optional o
        pointer r
        integer o, r
        allocate(r)
        r = 1
        if (present(o)) r = o
    end function

    integer function twice(i)
        integer, intent(in) :: i
        twice = 2*i
    end function
end module

program attribute_stmt_01
    use attribute_stmt_01_mod
    implicit none
    integer :: n, a4(4)
    integer, target :: w, a2(2)
    integer, allocatable :: ia, a(:)
    integer, pointer :: ip, iap(:)
    type(t) :: v

    call optional_scalar(n)
    if (n /= 0) error stop
    call optional_scalar(n, 3)
    if (n /= 3) error stop
    call optional_array(n)
    if (n /= 0) error stop
    call optional_array(n, [3, 4])
    if (n /= 7) error stop
    call optional_dimension(n)
    if (n /= 0) error stop
    call optional_dimension(n, [3, 4])
    if (n /= 7) error stop
    call dimension_optional(n)
    if (n /= 0) error stop
    call dimension_optional(n, [3, 4])
    if (n /= 7) error stop
    call optional_string(n)
    if (n /= 0) error stop
    call optional_string(n, "abc")
    if (n /= 3) error stop
    call optional_procedure(n)
    if (n /= 0) error stop
    call optional_procedure(n, twice)
    if (n /= 4) error stop
    call optional_component(n)
    if (n /= 3) error stop
    call optional_component(n, 4)
    if (n /= 7) error stop
    call dimension_derived_type(n, [t(3), t(4)])
    if (n /= 7) error stop

    v%i = 1
    allocate(a(3))
    call intent_out(v, a)
    if (v%i /= 5) error stop
    if (allocated(a)) error stop

    allocate(ip, iap(2))
    ip = 5
    iap = 6
    call pointers(n, ip, iap)
    if (n /= 17) error stop
    deallocate(ip, iap)

    allocate(a(3))
    call allocatables(ia, a)
    if (ia /= 3) error stop

    w = 1
    call targets(w)
    if (w /= 8) error stop

    a4 = [1, 2, 3, 4]
    call contiguous_array(n, a4(1:4:2))
    if (n /= 4) error stop

    call all_attributes(n)
    if (n /= 0) error stop
    a2 = [3, 4]
    call all_attributes(n, a2)
    if (n /= 7) error stop
    if (any(a2 /= 0)) error stop

    call in_entry(n)
    if (n /= 1) error stop
    w = 3
    call entry_stmt(n, w)
    if (n /= 3) error stop
    call entry_stmt(n, w, 4)
    if (n /= 7) error stop

    ip => with_result()
    if (ip /= 1) error stop
    deallocate(ip)
    ip => with_result(3)
    if (ip /= 3) error stop
    deallocate(ip)
end program
