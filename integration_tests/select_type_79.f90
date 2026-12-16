module select_type_79_m
    use iso_c_binding, only: c_loc, c_ptr, c_associated
    implicit none
    integer :: fin_count = 0

    type, abstract :: base_t
    end type

    type, extends(base_t) :: item_t
        integer :: v = 0
    contains
        final :: fin_item
    end type
contains
    subroutine fin_item(self)
        type(item_t), intent(inout) :: self
        fin_count = fin_count + 1
    end subroutine

    subroutine bump_item(self)
        type(item_t), intent(inout) :: self
        self%v = self%v + 10
    end subroutine
end module

program select_type_79
    use select_type_79_m
    implicit none
    class(base_t), allocatable, target :: x
    integer :: sz
    type(c_ptr) :: p1, p2

    allocate(item_t :: x)
    select type (x)
    type is (item_t)
        x%v = 42
        sz = storage_size(x)
        if (sz <= 0) error stop 1
        p1 = c_loc(x)
        p2 = c_loc(x%v)
        if (.not. c_associated(p1, p2)) error stop 2
        call bump_item(x)
        if (x%v /= 52) error stop 3
    class default
        error stop 4
    end select
    if (fin_count /= 0) error stop 5

    deallocate(x)
    if (fin_count /= 1) error stop 6
    print *, "ok"
end program
