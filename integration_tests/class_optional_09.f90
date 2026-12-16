module class_optional_09_mod
    implicit none
    type, abstract :: shape_t
        integer :: v = 0
    contains
        procedure(area_i), deferred :: area
        procedure :: count_with
    end type
    abstract interface
        integer function area_i(self)
            import :: shape_t
            class(shape_t), intent(in) :: self
        end function
    end interface
    type, extends(shape_t) :: square_t
        integer :: w = 0
    contains
        procedure :: area => square_area
    end type
contains
    integer function square_area(self)
        class(square_t), intent(in) :: self
        square_area = self%v * self%v
    end function

    integer function count_assumed(x) result(r)
        class(shape_t), optional :: x(:)
        r = -1
        if (present(x)) r = size(x)
    end function

    integer function count_assumed_rank2(x) result(r)
        class(shape_t), optional :: x(:, :)
        r = -1
        if (present(x)) r = size(x)
    end function

    integer function count_explicit(x) result(r)
        class(shape_t), optional :: x(2)
        r = -1
        if (present(x)) r = x(1)%v + x(2)%area()
    end function

    integer function count_rank2(x) result(r)
        class(shape_t), optional :: x(2, 3)
        r = -1
        if (present(x)) r = x(2, 3)%v
    end function

    integer function forward_assumed(x) result(r)
        class(shape_t), optional :: x(:)
        r = count_assumed(x)
    end function

    integer function forward_explicit(x) result(r)
        class(shape_t), optional :: x(:)
        r = count_explicit(x)
    end function

    subroutine set_values(x)
        class(shape_t), optional, intent(out) :: x(:)
        if (present(x)) x%v = 7
    end subroutine

    integer function count_with(self, x) result(r)
        class(shape_t), intent(in) :: self
        class(shape_t), optional, intent(in) :: x(:)
        r = self%v
        if (present(x)) r = r + size(x)
    end function

    subroutine use_local()
        type(square_t) :: b(2), c(2, 3)
        b(1)%v = 4
        b(2)%v = 5
        c%v = 6
        if (count_assumed() /= -1) error stop
        if (count_assumed_rank2() /= -1) error stop
        if (count_explicit() /= -1) error stop
        if (count_rank2() /= -1) error stop
        if (forward_assumed() /= -1) error stop
        if (forward_explicit() /= -1) error stop
        if (b(1)%count_with() /= 4) error stop
        call set_values()
        if (count_assumed(b) /= 2) error stop
        if (count_assumed_rank2(c) /= 6) error stop
        if (count_explicit(b) /= 29) error stop
        if (count_rank2(c) /= 6) error stop
        if (forward_assumed(b) /= 2) error stop
        if (forward_explicit(b) /= 29) error stop
        if (b(1)%count_with(b) /= 6) error stop
        call set_values(b)
        if (any(b%v /= 7)) error stop
    end subroutine
end module

program class_optional_09
    use class_optional_09_mod
    implicit none
    integer :: i
    do i = 1, 3
        call use_local()
        call use_internal()
    end do
    if (count_assumed() /= -1) error stop
    if (count_assumed_rank2() /= -1) error stop
    if (count_explicit() /= -1) error stop
    if (count_rank2() /= -1) error stop
    if (forward_assumed() /= -1) error stop
    if (forward_explicit() /= -1) error stop
    call set_values()
    print *, "ok"
contains
    subroutine use_internal()
        if (count_assumed() /= -1) error stop
        if (count_assumed_rank2() /= -1) error stop
    end subroutine
end program
