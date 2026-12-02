! A scalar pointer function result referenced as a value is the value of
! its target: in an assignment, a kind conversion, a comparison, an
! arithmetic expression, an array expression and a SELECT CASE selector,
! for a module function and a type-bound function.
module pointer_function_result_05_m
    implicit none
    integer(8), target :: t = 20
    real(8), target :: rt = 1.5d0
    logical, target :: lt = .true.
    complex(4), target :: ct = (1.0, 2.0)

    type :: map_t
        integer :: v(3) = [10, 20, 30]
    contains
        procedure :: at
    end type
contains
    function it() result(r)
        integer(8), pointer :: r
        r => t
    end function

    function rp() result(r)
        real(8), pointer :: r
        r => rt
    end function

    function lp() result(r)
        logical, pointer :: r
        r => lt
    end function

    function cp() result(r)
        complex(4), pointer :: r
        r => ct
    end function

    function at(self, i) result(r)
        class(map_t), target, intent(in) :: self
        integer, intent(in) :: i
        integer, pointer :: r
        r => self%v(i)
    end function

    subroutine check_ptr(p)
        integer(8), pointer, intent(in) :: p
        if (.not. associated(p, t)) error stop
    end subroutine

    subroutine increment(x)
        integer(8), intent(inout) :: x
        x = x + 1
    end subroutine
end module

program pointer_function_result_05
    use pointer_function_result_05_m
    implicit none
    integer(8) :: c
    integer :: h
    integer(8), pointer :: p
    real(8) :: r8
    real(4) :: r4
    logical :: l
    complex(4) :: z
    type(map_t), target :: m
    integer(8) :: b(3)

    c = it()
    if (c /= 20) error stop
    h = it()
    if (h /= 20) error stop
    if (it() /= c) error stop
    c = it() + 1
    if (c /= 21) error stop
    c = -it()
    if (c /= -20) error stop

    r8 = rp()
    if (r8 /= 1.5d0) error stop
    r4 = rp()
    if (r4 /= 1.5) error stop
    if (rp() * 2 /= 3.0d0) error stop

    l = lp()
    if (.not. l) error stop
    if (.not. lp()) error stop

    z = cp()
    if (z /= (1.0, 2.0)) error stop
    if (cp() + (1.0, 0.0) /= (2.0, 2.0)) error stop

    h = m%at(2)
    if (h /= 20) error stop
    c = m%at(3)
    if (c /= 30) error stop
    if (m%at(1) /= 10) error stop
    h = m%at(1) + m%at(3)
    if (h /= 40) error stop

    b = it()
    if (any(b /= 20)) error stop
    b = [1, 2, 3]
    b = b * it() + it()
    if (any(b /= [40, 60, 80])) error stop

    select case (it())
    case (20)
    case default
        error stop
    end select
    select case (m%at(2))
    case (20)
    case default
        error stop
    end select

    ! The pointer itself is still used where a pointer is required
    p => it()
    if (.not. associated(p, t)) error stop
    if (.not. associated(it(), t)) error stop
    call check_ptr(it())
    call increment(it())
    if (t /= 21) error stop

    print *, "ok"
end program
