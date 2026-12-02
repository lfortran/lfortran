module class_optional_06_mod
    implicit none
    type :: item_t
        integer :: v = 0
    contains
        procedure :: count_with
    end type
    type, extends(item_t) :: big_item_t
        integer :: w = 0
    end type
    type, abstract :: base_t
        integer :: v = 0
    end type
    type, extends(base_t) :: impl_t
    end type
contains
    integer function count_assumed(x) result(r)
        class(item_t), optional :: x(:)
        r = -1
        if (present(x)) r = size(x)
    end function

    integer function count_explicit(x) result(r)
        class(item_t), optional :: x(2)
        r = -1
        if (present(x)) r = x(1)%v + x(2)%v
    end function

    integer function count_rank2(x) result(r)
        class(base_t), optional :: x(2, 3)
        r = -1
        if (present(x)) r = x(2, 3)%v
    end function

    integer function count_any(x) result(r)
        class(*), optional :: x(:)
        r = -1
        if (present(x)) r = size(x)
    end function

    subroutine set_values(x)
        class(item_t), optional, intent(out) :: x(:)
        if (present(x)) x%v = 7
    end subroutine

    integer function count_with(self, x) result(r)
        class(item_t), intent(in) :: self
        class(item_t), optional, intent(in) :: x(:)
        r = self%v
        if (present(x)) r = r + size(x)
    end function

    subroutine use_local()
        type(big_item_t) :: b(2)
        type(impl_t) :: c(2, 3)
        b(1)%v = 4
        b(2)%v = 5
        c%v = 6
        if (count_assumed() /= -1) error stop
        if (count_explicit() /= -1) error stop
        if (count_rank2() /= -1) error stop
        if (count_any() /= -1) error stop
        if (b(1)%count_with() /= 4) error stop
        call set_values()
        if (count_assumed(b) /= 2) error stop
        if (count_explicit(b) /= 9) error stop
        if (count_rank2(c) /= 6) error stop
        if (count_any(b) /= 2) error stop
        if (b(1)%count_with(b) /= 6) error stop
        call set_values(b)
        if (any(b%v /= 7)) error stop
    end subroutine
end module

program class_optional_06
    use class_optional_06_mod
    implicit none
    integer :: i
    do i = 1, 3
        call use_local()
    end do
    if (count_assumed() /= -1) error stop
    if (count_explicit() /= -1) error stop
    if (count_rank2() /= -1) error stop
    if (count_any() /= -1) error stop
    call set_values()
    print *, "ok"
end program
