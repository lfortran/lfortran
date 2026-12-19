! An array of an extension of t that is a TARGET, given to a class(t), pointer,
! intent(in) array dummy, keeps its own dynamic type there.
module pointer_intent_in_08_mod
    implicit none
    type :: t
        integer :: v = 0
    contains
        procedure :: get
    end type
    type, extends(t) :: t2
        integer :: w = 0
    contains
        procedure :: get => get2
    end type
contains
    integer function get(self)
        class(t), intent(in) :: self
        get = self%v
    end function

    integer function get2(self)
        class(t2), intent(in) :: self
        get2 = self%v + self%w
    end function

    integer function total(p)
        class(t), pointer, intent(in) :: p(:)
        integer :: i
        total = 0
        do i = lbound(p, 1), ubound(p, 1)
            total = total + p(i)%get()
        end do
        select type (p)
        type is (t2)
            total = total + 1000
        end select
    end function

    integer function count_t2(p)
        class(t), pointer, intent(in), optional :: p(:)
        count_t2 = -1
        if (.not. present(p)) return
        select type (p)
        type is (t2)
            count_t2 = size(p)
        class default
            count_t2 = 0
        end select
    end function

    subroutine show(p, n)
        class(t), pointer, intent(in), optional :: p(:)
        integer, intent(in) :: n
        if (count_t2(p) /= n) error stop 1
    end subroutine

    subroutine forward(x, n)
        type(t2), target, intent(in), optional :: x(:)
        integer, intent(in) :: n
        call show(x, n)
    end subroutine
end module

program pointer_intent_in_08
    use pointer_intent_in_08_mod
    implicit none
    type(t2), target :: c(2)
    type(t2), allocatable, target :: d(:)
    type(t), target :: a(3)

    c%v = [1, 2]
    c%w = [10, 20]
    allocate(d(3))
    d%v = [3, 4, 5]
    d%w = 100
    a%v = 7

    if (total(c) /= 1033) error stop 10
    if (total(d) /= 1312) error stop 11
    if (total(a) /= 21) error stop 12
    call show(c, 2)
    call show(d, 3)
    call show(a, 0)
    call forward(c, 2)
    call forward(n=-1)
    print *, total(c), total(d), total(a)
end program
