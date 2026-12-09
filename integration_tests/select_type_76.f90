module select_type_76_mod
    implicit none

    type :: matcher
    contains
        procedure :: first_kind
    end type matcher

    type :: box
        class(*), allocatable :: items(:)
    end type box

    type :: point
        integer :: x = 0
    end type point

contains

    ! `select type` on a constant element of a class(*) array, in a
    ! type-bound procedure
    subroutine first_kind(this, items, res)
        class(matcher), intent(in) :: this
        class(*), intent(in) :: items(:)
        integer, intent(out) :: res
        res = 0
        select type (e => items(1))
        type is (real)
            res = 1
            if (abs(e - 1.5) > 1e-6) error stop
        type is (integer)
            res = 2
            if (e /= 7) error stop
        type is (character(*))
            res = 3
            if (len(e) /= 2) error stop
            if (e /= "ab") error stop
        type is (point)
            res = 4
            if (e%x /= 5) error stop
        class default
            res = 5
        end select
    end subroutine first_kind

    ! Variable index
    integer function int_at(items, i) result(r)
        class(*), intent(in) :: items(:)
        integer, intent(in) :: i
        r = -1
        select type (e => items(i))
        type is (integer)
            r = e
        type is (logical)
            r = -2
        end select
    end function int_at

    ! Element of a rank-2 array
    real function real_at(items, i, j) result(r)
        class(*), intent(in) :: items(:, :)
        integer, intent(in) :: i, j
        r = -1.0
        select type (e => items(i, j))
        type is (real)
            r = e
        class default
            error stop
        end select
    end function real_at

    ! The associate name is definable when the selector is
    subroutine scale_at(items, i)
        class(*), intent(inout) :: items(:)
        integer, intent(in) :: i
        select type (e => items(i))
        type is (integer)
            e = 10 * e
        class default
            error stop
        end select
    end subroutine scale_at

end module select_type_76_mod

program select_type_76
    use select_type_76_mod
    implicit none
    type(matcher) :: m
    type(box) :: b
    type(point) :: pts(2)
    integer :: res, a(3)
    real :: r2(2, 2)
    class(*), allocatable :: local(:)

    call m%first_kind([1.5, 2.5], res)
    if (res /= 1) error stop
    call m%first_kind([7, 8], res)
    if (res /= 2) error stop
    call m%first_kind(["ab", "cd"], res)
    if (res /= 3) error stop
    pts(1)%x = 5
    call m%first_kind(pts, res)
    if (res /= 4) error stop
    call m%first_kind([.true.], res)
    if (res /= 5) error stop

    a = [7, 8, 9]
    if (int_at(a, 1) /= 7) error stop
    if (int_at(a, 3) /= 9) error stop
    if (int_at([.true., .false.], 2) /= -2) error stop
    if (int_at([1.0, 2.0], 2) /= -1) error stop

    r2 = reshape([1.0, 2.0, 3.0, 4.0], [2, 2])
    if (abs(real_at(r2, 1, 2) - 3.0) > 1e-6) error stop

    call scale_at(a, 2)
    if (any(a /= [7, 80, 9])) error stop

    ! Element of a class(*) array component
    allocate(b%items(2), source=[7, 8])
    select type (e => b%items(2))
    type is (integer)
        if (e /= 8) error stop
    class default
        error stop
    end select

    ! Element of a local allocatable class(*) array
    allocate(local(2), source=[2.5, 3.5])
    select type (e => local(2))
    type is (real)
        if (abs(e - 3.5) > 1e-6) error stop
    class default
        error stop
    end select

    print *, "ok"
end program select_type_76
