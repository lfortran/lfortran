module class_prefix_return_01_mod
    implicit none

    type :: base
        integer :: x = 0
    end type

    type, extends(base) :: child
        integer :: y = 0
    end type

contains

    class(base) function make_alloc(v) result(res)
        integer, intent(in) :: v
        allocatable :: res
        allocate(child :: res)
        select type (res)
        type is (child)
            res%x = v
            res%y = 2 * v
        end select
    end function

    class(base) function make_ptr(t)
        type(child), target, intent(in) :: t
        pointer :: make_ptr
        make_ptr => t
    end function

    class(*) function make_any_alloc(v) result(res)
        integer, intent(in) :: v
        allocatable :: res
        allocate(res, source=v)
    end function

    class(*) function make_any_ptr(x)
        integer, target, intent(in) :: x
        pointer :: make_any_ptr
        make_any_ptr => x
    end function

end module

program class_prefix_return_01
    use class_prefix_return_01_mod
    implicit none

    class(base), allocatable :: a, b
    class(base), pointer :: p
    class(*), allocatable :: ua
    class(*), pointer :: up
    type(child), target :: tgt
    integer, target :: itgt

    tgt = child(10, 20)
    itgt = 99

    a = make_alloc(5)
    select type (a)
    type is (child)
        if (a%x /= 5 .or. a%y /= 10) error stop 1
    class default
        error stop 2
    end select

    p => make_ptr(tgt)
    select type (p)
    type is (child)
        if (p%x /= 10 .or. p%y /= 20) error stop 3
    class default
        error stop 4
    end select

    ua = make_any_alloc(42)
    select type (ua)
    type is (integer)
        if (ua /= 42) error stop 5
    class default
        error stop 6
    end select

    up => make_any_ptr(itgt)
    select type (up)
    type is (integer)
        if (up /= 99) error stop 7
    class default
        error stop 8
    end select

    b = make_internal(7)
    select type (b)
    type is (child)
        if (b%x /= 7 .or. b%y /= 14) error stop 9
    class default
        error stop 10
    end select

    print *, "ok"

contains

    class(base) function make_internal(v)
        integer, intent(in) :: v
        allocatable :: make_internal
        allocate(child :: make_internal)
        select type (make_internal)
        type is (child)
            make_internal%x = v
            make_internal%y = 2 * v
        end select
    end function

end program
