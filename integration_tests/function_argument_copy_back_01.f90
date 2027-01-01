! A component of an array of derived type is an argument of a function and is
! defined by the same statement, or by a statement in its block (#21960)
module function_argument_copy_back_01_m
    implicit none
    type :: tank_t
        integer :: id = 0
        real :: level = 1
        character(4) :: name = "abcd"
        real :: flow(2) = 1
    end type
    type :: sample_t
        real, allocatable :: values(:)
    end type
    type :: shape_t
        integer :: n = 0
    end type
    type, extends(shape_t) :: named_shape_t
        character(:), allocatable :: name
    end type
    integer :: calls = 0
contains
    ! The dummy arguments without INTENT are only read
    real function total(v)
        real :: v(:)
        calls = calls + 1
        total = sum(v)
    end function

    ! The component is not copied for a TARGET dummy argument
    real function total_target(v)
        real, target :: v(:)
        total_target = sum(v)
    end function

    function twice_target(v) result(r)
        real, target, intent(in) :: v(:)
        real :: r(size(v))
        r = 2*v
    end function

    real function total_of(n, v)
        integer :: n
        real :: v(n)
        total_of = sum(v)
    end function

    function twice(v) result(r)
        real :: v(:)
        real :: r(size(v))
        r = 2*v
    end function

    function reversed(v) result(r)
        real :: v(:)
        real, allocatable :: r(:)
        allocate(r(size(v)))
        r = v(size(v):1:-1)
    end function

    function last(names) result(r)
        character(*) :: names(:)
        character(len(names)) :: r
        r = names(size(names))
    end function

    function sample(v) result(r)
        real :: v(:)
        type(sample_t) :: r
        r%values = 2*v
    end function

    function any_total(v) result(r)
        real :: v(:)
        class(*), allocatable :: r
        allocate(r, source=sum(v))
    end function

    function new_shape(v) result(r)
        real :: v(:)
        class(shape_t), allocatable :: r
        allocate(r, source=named_shape_t(nint(sum(v)), "abc"))
    end function

    function shared_shape(v) result(r)
        real :: v(:)
        class(shape_t), pointer :: r
        type(named_shape_t), target, save :: s
        s%n = nint(sum(v))
        s%name = "abcd"
        r => s
    end function

    integer function shape_value(s)
        class(shape_t), intent(in) :: s
        shape_value = s%n
        select type (s)
        type is (named_shape_t)
            shape_value = s%n + 100*len(s%name)
        end select
    end function

    subroutine get_shape_value(s, n)
        class(shape_t), intent(in) :: s
        integer, intent(out) :: n
        n = shape_value(s)
    end subroutine

    ! An index that depends on `i`
    integer function shifted(i, v)
        integer, intent(in) :: i
        real :: v(:)
        shifted = i + nint(sum(v))
        if (shifted > 6 .or. shifted < 1) shifted = 1
    end function

    real function total_of_sample(s)
        type(sample_t), intent(in) :: s
        total_of_sample = sum(s%values)
    end function

    real function real_value(x)
        class(*), intent(in) :: x
        real_value = -1
        select type (x)
        type is (real)
            real_value = x
        end select
    end function

    ! Adds 1 to the elements
    logical function raise(v, limit)
        real, intent(inout) :: v(:)
        real, intent(in) :: limit
        calls = calls + 1
        v = v + 1
        raise = v(1) <= limit
    end function

    integer function leave(a)
        type(tank_t), intent(inout) :: a(:)
        leave = 1
        if (total(a%level) > 2) then
            a%level = 8
            return
        end if
        leave = 2
    end function

    subroutine add(v, x)
        real, intent(inout) :: v(:)
        real, intent(in) :: x
        v = v + x
    end subroutine
end module

program function_argument_copy_back_01
    use function_argument_copy_back_01_m
    implicit none
    type(tank_t) :: a(3), b(3)
    type(tank_t), allocatable :: c(:)
    type(tank_t), target :: d(3)
    type(tank_t), pointer :: p(:)
    real, allocatable :: copy(:)
    real :: w(3)
    integer :: n, m
    character(10) :: line = "2 7 8"
    integer :: found(6)

    ! Assignments
    a%level = total(a%level)
    if (any(a%level /= 3)) error stop 1
    a%level = 1 + total_of(3, a%level)/9
    if (any(a%level /= 2)) error stop 2
    a%level = twice(a%level)
    if (any(a%level /= 4)) error stop 3
    a(1:3:2)%level = 1 + total(a(1:3:2)%level)
    if (any(a%level /= [9, 4, 9])) error stop 4
    a%level = total(twice(a%level)) + total(a%level)
    if (any(a%level /= 66)) error stop 5
    a%flow(2) = total(a%flow(2))
    if (any(a%flow(2) /= 3) .or. any(a%flow(1) /= 1)) error stop 6
    a(3)%name = "wxyz"
    a%name = last(a%name)
    if (any(a%name /= "wxyz")) error stop 7
    allocate(c(3))
    c%level = total(c%level)
    if (any(c%level /= 3)) error stop 8
    p => d(3:1:-1)
    d%level = [1, 2, 3]
    p%level = twice(p%level)
    if (any(d%level /= [2, 4, 6])) error stop 9

    ! Conditions
    a%level = 1
    if (total(a%level) > 2) a%level = 7
    if (any(a%level /= 7)) error stop 10
    if (raise(a%level, 0.0)) then
        a%level = 0
    else if (raise(a%level, 9.0)) then
        a%level = a%level + 1
    end if
    if (any(a%level /= 10)) error stop 11
    if (raise(a%level, 11.0)) then
        a%level = a%level + 1
    else if (raise(a%level, 99.0)) then
        a%level = 0
    end if
    if (any(a%level /= 12)) error stop 12
    select case (nint(total(a%level)))
    case (36)
        a%level = 2
    case default
        a%level = 0
    end select
    if (any(a%level /= 2)) error stop 13
    if (a(1)%id == 0 .and. raise(a%level, 3.0)) a%level = 2*a%level
    if (any(a%level /= 6)) error stop 14
    if (a(1)%id == 1 .or. total(a%level) > 17) a%level = 1
    if (any(a%level /= 1)) error stop 15

    ! Loops
    n = 0
    do while (raise(a%level, 5.0))
        n = n + 1
        if (n == 2) cycle
        a%level = a%level + 1
    end do
    if (n /= 3 .or. any(a%level /= 7)) error stop 16
    a%level = 1
    do n = 1, nint(total(a%level))
        a(n)%level = n
    end do
    if (any(a%level /= [1, 2, 3])) error stop 17
    do n = 1, 3
        if (total(a%level) > 2) then
            a%level = 5
            exit
        end if
    end do
    if (any(a%level /= 5)) error stop 18

    ! Other statements
    b(nint(total(b%level)))%level = 4
    if (any(b%level /= [1, 1, 4])) error stop 19
    call add(b%level, total(b%level))
    if (any(b%level /= [7, 7, 10])) error stop 20
    allocate(copy, source=twice(b%level))
    if (any(copy /= [14, 14, 20])) error stop 21
    w = [0, 1, 1]
    where (w*twice(b%level) > 0) b%level = w
    if (any(b%level /= [7, 1, 1])) error stop 22
    if (leave(b) /= 1) error stop 23
    if (any(b%level /= 8)) error stop 24

    calls = 0
    a%level = total(a%level) + 1
    if (a(1)%id == 0 .or. raise(a%level, 1.0)) a%level = 2
    if (calls < 1 .or. calls > 2) error stop 25

    ! Results of derived type and polymorphic results
    a%level = total_of_sample(sample(a%level))
    if (any(a%level /= 12)) error stop 26
    if (real_value(any_total(a%level)) > 35) a%level = 1
    if (any(a%level /= 1)) error stop 27
    a%level = shape_value(new_shape(a%level))
    if (any(a%level /= 303)) error stop 28
    if (shape_value(new_shape(a%level)) > 1200) a%level = 1
    if (any(a%level /= 1)) error stop 29
    if (shape_value(shared_shape(a%level)) == 403) a%level = 2
    if (any(a%level /= 2)) error stop 30
    call get_shape_value(new_shape(a%level), n)
    if (n /= 306) error stop 31
    call get_shape_value(shared_shape(a%level), n)
    if (n /= 406) error stop 32

    ! The extent of the result of `twice` depends on another reference
    a%level = [1, 2, 3]
    w = 0
    where (twice(reversed(a%level)) > 3) w = 5
    if (any(w /= [5, 5, 0])) error stop 35
    where (w > 1)
        w = 1
    elsewhere (twice(reversed(a%level)) > 1)
        a%level = 8
    end where
    if (any(a%level /= [1, 2, 8])) error stop 36
    a%level = twice(reversed(a%level))
    if (any(a%level /= [16, 4, 2])) error stop 37

    a%level = [1, 2, 3]
    a%level = total_target(a%level) + total(a%level)
    if (any(a%level /= 12)) error stop 38
    if (total_target(twice(a%level)) > 71) a%level = total_target(a%level)
    if (any(a%level /= 36)) error stop 39
    a%level = [1, 2, 3]
    where (total_target(a%level)*a%level > 6) a%level = 7
    if (any(a%level /= [1, 7, 7])) error stop 40
    where (twice_target(a%level) > 4) a%level = 0
    if (any(a%level /= [1, 0, 0])) error stop 41

    ! An input item may depend on the items before it
    a%level = 1
    n = 9
    found = 0
    read (line, *) n, found(shifted(n, a%level)), m
    if (n /= 2 .or. m /= 8) error stop 33
    if (any(found /= [0, 0, 0, 0, 7, 0])) error stop 34
    print *, a%level
end program
