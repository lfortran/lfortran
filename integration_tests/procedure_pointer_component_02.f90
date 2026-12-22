module procedure_pointer_component_02_mod
    implicit none

    integer :: counter = 0

    type :: t_pass
        integer :: val = 0
        procedure(pass_i), pointer, pass :: pf => null()
    end type t_pass

    abstract interface
        subroutine sub_i()
        end subroutine sub_i

        function fn_i(x) result(r)
            integer, intent(in) :: x
            integer :: r
        end function fn_i

        subroutine pass_i(self, x)
            import :: t_pass
            class(t_pass), intent(inout) :: self
            integer, intent(in) :: x
        end subroutine pass_i
    end interface

    type :: inner_t
        procedure(sub_i), pointer, nopass :: f => null()
        procedure(fn_i), pointer, nopass :: g => null()
    end type inner_t

    type :: outer_t
        type(inner_t) :: in
        type(inner_t), allocatable :: in_alloc
        type(inner_t), pointer :: in_ptr => null()
        type(inner_t) :: arr(2)
    end type outer_t

contains

    subroutine inc_one()
        counter = counter + 1
    end subroutine inc_one

    subroutine inc_ten()
        counter = counter + 10
    end subroutine inc_ten

    function double_it(x) result(r)
        integer, intent(in) :: x
        integer :: r
        r = 2 * x
    end function double_it

    subroutine add_val(self, x)
        class(t_pass), intent(inout) :: self
        integer, intent(in) :: x
        self%val = self%val + x
    end subroutine add_val

    subroutine set_sub_out(f)
        procedure(sub_i), pointer, intent(out) :: f
        f => inc_one
    end subroutine set_sub_out

    subroutine set_sub_unspec(f)
        procedure(sub_i), pointer :: f
        f => inc_ten
    end subroutine set_sub_unspec

    subroutine swap_sub_inout(f)
        procedure(sub_i), pointer, intent(inout) :: f
        if (.not. associated(f)) error stop 101
        call f()
        f => inc_ten
    end subroutine swap_sub_inout

    subroutine clear_sub_inout(f)
        procedure(sub_i), pointer, intent(inout) :: f
        if (.not. associated(f)) error stop 102
        nullify(f)
    end subroutine clear_sub_inout

    subroutine set_fn_out(g)
        procedure(fn_i), pointer, intent(out) :: g
        g => double_it
    end subroutine set_fn_out

    subroutine set_pass_out(p)
        procedure(pass_i), pointer, intent(out) :: p
        p => add_val
    end subroutine set_pass_out

    integer function set_via_function(f) result(r)
        procedure(sub_i), pointer, intent(out) :: f
        f => inc_one
        r = 42
    end function set_via_function

    subroutine check_assoc_in(f, expect_assoc)
        procedure(sub_i), pointer, intent(in) :: f
        logical, intent(in) :: expect_assoc
        if (associated(f) .neqv. expect_assoc) error stop 103
        if (expect_assoc) call f()
    end subroutine check_assoc_in

    subroutine call_nonptr_dummy(f)
        procedure(sub_i) :: f
        call f()
    end subroutine call_nonptr_dummy

    function get_ptr(p) result(res)
        procedure(sub_i) :: p
        procedure(sub_i), pointer :: res
        res => p
    end function get_ptr

    function get_null_ptr() result(res)
        procedure(sub_i), pointer :: res
        res => null()
    end function get_null_ptr

    subroutine init_class_dummy(x)
        class(inner_t), intent(inout) :: x
        call set_sub_out(x%f)
    end subroutine init_class_dummy

end module procedure_pointer_component_02_mod

program procedure_pointer_component_02
    use procedure_pointer_component_02_mod
    implicit none

    type(inner_t) :: s, s_host
    type(inner_t), target :: tgt
    type(outer_t) :: o
    type(t_pass) :: tp
    class(inner_t), allocatable :: cls
    integer :: r

    ! 1. intent(out) on subroutine procedure-pointer component
    call set_sub_out(s%f)
    if (.not. associated(s%f)) error stop 1
    call s%f()
    if (counter /= 1) error stop 2

    ! 2. intent(inout): read incoming, invoke, and reassociate
    call swap_sub_inout(s%f)
    if (counter /= 2) error stop 3
    if (.not. associated(s%f)) error stop 4
    call s%f()
    if (counter /= 12) error stop 5

    ! 3. intent(in) with associated component, and non-pointer dummy procedure
    call check_assoc_in(s%f, .true.)
    if (counter /= 22) error stop 6
    call call_nonptr_dummy(s%f)
    if (counter /= 32) error stop 7

    ! 4. intent(inout) nullify
    call clear_sub_inout(s%f)
    if (associated(s%f)) error stop 8
    call check_assoc_in(s%f, .false.)

    ! 5. unspecified intent
    call set_sub_unspec(s%f)
    if (.not. associated(s%f)) error stop 9
    call s%f()
    if (counter /= 42) error stop 10

    ! 6. function procedure-pointer component
    call set_fn_out(s%g)
    if (.not. associated(s%g)) error stop 11
    if (s%g(21) /= 42) error stop 12

    ! 7. pass procedure-pointer component
    call set_pass_out(tp%pf)
    if (.not. associated(tp%pf)) error stop 13
    call tp%pf(7)
    if (tp%val /= 7) error stop 14

    ! 8. nested, allocatable, pointer, and array-element derived-type components
    call set_sub_out(o%in%f)
    if (.not. associated(o%in%f)) error stop 15
    call o%in%f()
    if (counter /= 43) error stop 16

    allocate(o%in_alloc)
    call set_sub_out(o%in_alloc%f)
    if (.not. associated(o%in_alloc%f)) error stop 17
    call o%in_alloc%f()
    if (counter /= 44) error stop 18

    o%in_ptr => tgt
    call set_sub_out(o%in_ptr%f)
    if (.not. associated(tgt%f)) error stop 19
    call tgt%f()
    if (counter /= 45) error stop 20

    call set_sub_out(o%arr(2)%f)
    if (associated(o%arr(1)%f)) error stop 21
    if (.not. associated(o%arr(2)%f)) error stop 22
    call o%arr(2)%f()
    if (counter /= 46) error stop 23

    ! 9. polymorphic class variable and class dummy
    allocate(inner_t :: cls)
    call set_sub_out(cls%f)
    if (.not. associated(cls%f)) error stop 24
    call cls%f()
    if (counter /= 47) error stop 25

    call clear_sub_inout(s%f)
    call init_class_dummy(s)
    if (.not. associated(s%f)) error stop 26
    call s%f()
    if (counter /= 48) error stop 27

    ! 10. function call with procedure-pointer dummy argument
    call clear_sub_inout(s%f)
    r = set_via_function(s%f)
    if (r /= 42) error stop 28
    if (.not. associated(s%f)) error stop 29
    call s%f()
    if (counter /= 49) error stop 30

    ! 11. host-associated derived-type component in internal subroutine
    call set_host_comp()
    if (.not. associated(s_host%f)) error stop 31
    call s_host%f()
    if (counter /= 50) error stop 32

    ! 12. rvalue procedure pointers (function results) to intent(in) dummy
    call check_assoc_in(get_ptr(inc_one), .true.)
    if (counter /= 51) error stop 33
    call check_assoc_in(get_null_ptr(), .false.)

    print *, "ok"

contains

    subroutine set_host_comp()
        call set_sub_out(s_host%f)
    end subroutine set_host_comp

end program procedure_pointer_component_02
