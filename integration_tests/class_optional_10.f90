! A polymorphic array passed to an optional array dummy of its declared type:
! only the parent part of each element is passed, and an absent, unallocated or
! disassociated actual leaves the dummy absent.
module class_optional_10_mod
    implicit none
    type :: t
        integer :: y = 1
    end type
    type, extends(t) :: t2
        integer :: z = 2
    end type
contains
    integer function total(x)
        type(t), intent(in), optional :: x(:)
        total = -1
        if (present(x)) total = sum(x%y)
    end function

    integer function forward(c)
        class(t), intent(in), optional :: c(:)
        forward = total(c)
    end function

    subroutine add(x)
        type(t), intent(inout), optional :: x(:)
        if (present(x)) x%y = x%y + 10
    end subroutine

    subroutine forward_add(c)
        class(t), intent(inout), optional :: c(:)
        call add(c)
    end subroutine
end module

program class_optional_10
    use class_optional_10_mod
    implicit none
    class(t), allocatable :: ca(:)
    class(t), pointer :: cp(:)
    type(t2) :: e(3)
    integer :: i

    e%y = [1, 2, 3]
    do i = 1, 2
        if (forward(e) /= 6) error stop
        if (forward() /= -1) error stop
    end do
    call forward_add(e)
    call forward_add()
    if (any(e%y /= [11, 12, 13]) .or. any(e%z /= 2)) error stop

    nullify(cp)
    do i = 1, 2
        if (total(ca) /= -1) error stop
        call add(ca)
        if (total(cp) /= -1) error stop
        call add(cp)
        allocate(t2 :: ca(3), cp(4))
        if (total(ca) /= 3) error stop
        call add(ca)
        if (total(ca) /= 33) error stop
        if (total(cp) /= 4) error stop
        call add(cp)
        if (total(cp) /= 44) error stop
        deallocate(ca, cp)
    end do
    print *, "ok"
end program
