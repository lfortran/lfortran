! Type-bound generic resolution with non-first PASS(arg) dummies, omitted
! optional dummies preceding PASS(arg), keyword arguments, mixed PASS/NOPASS
! specifics, and overridden parent generic specifics on extended types.
module generic_pass_02_m
    implicit none

    type :: Base
        integer :: val = 10
    contains
        procedure, pass(self) :: bump_opt
        procedure, pass(self) :: eval_opt
        procedure, nopass :: eval_fixed
        procedure :: step_one
        procedure, pass(self) :: step_pair
        generic :: bump => bump_opt
        generic :: eval => eval_opt, eval_fixed
        generic :: step => step_one, step_pair
    end type Base

    type, extends(Base) :: Child
        integer :: scale = 3
    contains
        procedure, pass(self) :: bump_opt => child_bump_opt
        procedure, pass(self) :: eval_opt => child_eval_opt
        procedure, pass(self) :: step_pair => child_step_pair
    end type Child

contains

    subroutine bump_opt(delta, self, extra)
        integer, intent(in), optional :: delta
        class(Base), intent(inout) :: self
        integer, intent(in), optional :: extra
        if (present(delta)) self%val = self%val + delta
        if (present(extra)) self%val = self%val + 100 * extra
        if (.not. present(delta) .and. .not. present(extra)) self%val = self%val + 1
    end subroutine bump_opt

    integer function eval_opt(delta, self, extra)
        integer, intent(in), optional :: delta
        class(Base), intent(in) :: self
        integer, intent(in), optional :: extra
        eval_opt = self%val
        if (present(delta)) eval_opt = eval_opt + delta
        if (present(extra)) eval_opt = eval_opt + 100 * extra
    end function eval_opt

    integer function eval_fixed(tag)
        character(len=*), intent(in) :: tag
        eval_fixed = 1000 + len(tag)
    end function eval_fixed

    subroutine child_bump_opt(delta, self, extra)
        integer, intent(in), optional :: delta
        class(Child), intent(inout) :: self
        integer, intent(in), optional :: extra
        if (present(delta)) self%val = self%val + self%scale * delta
        if (present(extra)) self%val = self%val + 100 * extra
        if (.not. present(delta) .and. .not. present(extra)) self%val = self%val + self%scale
    end subroutine child_bump_opt

    integer function child_eval_opt(delta, self, extra)
        integer, intent(in), optional :: delta
        class(Child), intent(in) :: self
        integer, intent(in), optional :: extra
        child_eval_opt = self%val * self%scale
        if (present(delta)) child_eval_opt = child_eval_opt + delta
        if (present(extra)) child_eval_opt = child_eval_opt + 100 * extra
    end function child_eval_opt

    subroutine step_one(self, x)
        class(Base), intent(inout) :: self
        integer, intent(in) :: x
        self%val = self%val + x
    end subroutine step_one

    subroutine step_pair(x, y, self)
        integer, intent(in) :: x, y
        class(Base), intent(inout) :: self
        self%val = self%val + x + 10 * y
    end subroutine step_pair

    subroutine child_step_pair(x, y, self)
        integer, intent(in) :: x, y
        class(Child), intent(inout) :: self
        self%val = self%val + self%scale * (x + 10 * y)
    end subroutine child_step_pair

end module generic_pass_02_m

program generic_pass_02
    use generic_pass_02_m
    implicit none
    type(Base) :: b
    type(Child) :: c

    ! Omitted optional dummy preceding PASS(self) in generic subroutine & function
    call b%bump()
    if (b%val /= 11) error stop 1
    if (b%eval() /= 11) error stop 2

    call b%bump(extra=2)
    if (b%val /= 211) error stop 3
    if (b%eval(extra=3) /= 511) error stop 4

    call b%bump(delta=4, extra=1)
    if (b%val /= 315) error stop 5
    if (b%eval(5) /= 320) error stop 6
    if (b%eval("abc") /= 1003) error stop 7
    if (b%eval(tag="abcd") /= 1004) error stop 8

    ! Overridden parent generic specifics on non-polymorphic extended type
    call c%bump()
    if (c%val /= 13) error stop 9
    if (c%eval() /= 39) error stop 10

    call c%bump(2)
    if (c%val /= 19) error stop 11
    if (c%eval(delta=1, extra=2) /= 258) error stop 12
    if (c%eval("xy") /= 1002) error stop 13

    ! Inherited generic mixing default PASS and overridden non-first PASS(self)
    call c%step(1)
    if (c%val /= 20) error stop 14
    call c%step(2, 3)
    if (c%val /= 116) error stop 15
    call c%step(y=4, x=1)
    if (c%val /= 239) error stop 16

    print *, "ok"
end program generic_pass_02
