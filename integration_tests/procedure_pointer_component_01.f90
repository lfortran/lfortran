module procedure_pointer_component_01_mod
    implicit none

    type :: counter_t
        integer :: val = 0
        procedure(add_pass_iface), pointer, pass :: add_pass => null()
        procedure(add_pass2_iface), pointer, pass(self) :: add_pass2 => null()
        procedure(add_nopass_iface), pointer, nopass :: add_nopass => null()
    end type counter_t

    abstract interface
        subroutine add_pass_iface(self, x, y)
            import :: counter_t
            class(counter_t), intent(inout) :: self
            integer, intent(in) :: x
            integer, intent(in), optional :: y
        end subroutine add_pass_iface

        subroutine add_pass2_iface(x, self, y)
            import :: counter_t
            integer, intent(in) :: x
            class(counter_t), intent(inout) :: self
            integer, intent(in), optional :: y
        end subroutine add_pass2_iface

        subroutine add_nopass_iface(res, x, y)
            integer, intent(out) :: res
            integer, intent(in) :: x
            integer, intent(in), optional :: y
        end subroutine add_nopass_iface
    end interface

contains

    subroutine add_pass_impl(self, x, y)
        class(counter_t), intent(inout) :: self
        integer, intent(in) :: x
        integer, intent(in), optional :: y
        self%val = self%val + x
        if (present(y)) self%val = self%val + y
    end subroutine add_pass_impl

    subroutine add_pass2_impl(x, self, y)
        integer, intent(in) :: x
        class(counter_t), intent(inout) :: self
        integer, intent(in), optional :: y
        self%val = self%val + 2 * x
        if (present(y)) self%val = self%val + y
    end subroutine add_pass2_impl

    subroutine add_nopass_impl(res, x, y)
        integer, intent(out) :: res
        integer, intent(in) :: x
        integer, intent(in), optional :: y
        res = x
        if (present(y)) res = res + y
    end subroutine add_nopass_impl

end module procedure_pointer_component_01_mod

program procedure_pointer_component_01
    use procedure_pointer_component_01_mod
    implicit none

    type(counter_t) :: c
    integer :: r

    c%add_pass => add_pass_impl
    c%add_pass2 => add_pass2_impl
    c%add_nopass => add_nopass_impl

    ! PASS (first position): positional, optional omitted/present, keyword
    call c%add_pass(3)
    if (c%val /= 3) error stop 1

    call c%add_pass(4, 5)
    if (c%val /= 12) error stop 2

    call c%add_pass(y=8, x=2)
    if (c%val /= 22) error stop 3

    call c%add_pass(x=1)
    if (c%val /= 23) error stop 4

    ! pass(self) in second position: positional, optional omitted/present, keyword
    call c%add_pass2(5)
    if (c%val /= 33) error stop 5

    call c%add_pass2(3, 4)
    if (c%val /= 43) error stop 6

    call c%add_pass2(2, y=7)
    if (c%val /= 54) error stop 7

    ! NOPASS: positional, optional omitted/present, keyword
    call c%add_nopass(r, 10)
    if (r /= 10) error stop 8

    call c%add_nopass(r, 10, 6)
    if (r /= 16) error stop 9

    call c%add_nopass(y=9, x=4, res=r)
    if (r /= 13) error stop 10

    call c%add_nopass(x=11, res=r)
    if (r /= 11) error stop 11

    print *, "ok"
end program procedure_pointer_component_01
