module class_procedure_null_01_m
    implicit none

    abstract interface
        subroutine ptr_arr_iface(q)
            integer, pointer, intent(in) :: q(:)
        end subroutine
        logical function ptr_arr_fn_iface(q)
            integer, pointer, intent(in) :: q(:)
        end function
    end interface

    type :: node
        type(node), pointer :: child => null()
        procedure(ptr_arr_iface), pointer, nopass :: psub => null()
        procedure(ptr_arr_fn_iface), pointer, nopass :: pfn => null()
    contains
        procedure, nopass :: s_nopass
        procedure :: setchild
        procedure, pass(self) :: setchild_second
        procedure, nopass :: f_nopass
        procedure :: f_pass
        procedure, pass(self) :: f_pass_second
        procedure, nopass :: s_opt
    end type

    type :: holder
        type(node) :: n
    end type

contains

    subroutine s_nopass(q)
        integer, pointer, intent(in) :: q(:)
        if (associated(q)) error stop 1
    end subroutine

    subroutine setchild(this, pos, other)
        class(node), intent(inout) :: this
        integer, intent(in) :: pos
        type(node), pointer, intent(in) :: other
        if (pos /= 1) error stop 2
        this%child => other
    end subroutine

    subroutine setchild_second(other, self, pos)
        type(node), pointer, intent(in) :: other
        class(node), intent(inout) :: self
        integer, intent(in) :: pos
        if (pos /= 2) error stop 3
        self%child => other
    end subroutine

    logical function f_nopass(q) result(res)
        integer, pointer, intent(in) :: q(:)
        res = associated(q)
    end function

    logical function f_pass(this, other) result(res)
        class(node), intent(in) :: this
        type(node), pointer, intent(in) :: other
        res = associated(other) .or. associated(this%child)
    end function

    logical function f_pass_second(other, self) result(res)
        type(node), pointer, intent(in) :: other
        class(node), intent(in) :: self
        res = associated(other) .or. associated(self%child)
    end function

    subroutine s_opt(x)
        integer, optional, intent(in) :: x
        if (present(x)) error stop 4
    end subroutine

end module

program class_procedure_null_01
    use class_procedure_null_01_m
    implicit none
    type(node), target :: n, target_node
    type(holder) :: h
    procedure(ptr_arr_iface), pointer :: pp_sub
    procedure(ptr_arr_fn_iface), pointer :: pp_fn

    ! nopass TBP subroutine with pointer array dummy
    call n%s_nopass(null())

    ! pass TBP subroutine with derived-type scalar pointer dummy
    n%child => target_node
    call n%setchild(1, null())
    if (associated(n%child)) error stop 10

    ! chained member access (n_member == 2)
    h%n%child => target_node
    call h%n%setchild(1, null())
    if (associated(h%n%child)) error stop 11

    ! non-first pass(self) dummy
    n%child => target_node
    call n%setchild_second(null(), 2)
    if (associated(n%child)) error stop 12

    ! TBP functions (nopass, pass, pass(self))
    if (n%f_nopass(null())) error stop 13
    if (n%f_pass(null())) error stop 14
    if (n%f_pass_second(null())) error stop 15

    ! bare null() as absent non-pointer non-allocatable optional dummy
    call n%s_opt(null())

    ! standalone procedure pointers and nopass procedure pointer components
    pp_sub => s_nopass
    pp_fn => f_nopass
    call pp_sub(null())
    if (pp_fn(null())) error stop 16

    n%psub => s_nopass
    n%pfn => f_nopass
    call n%psub(null())
    if (n%pfn(null())) error stop 17

    print *, "ok"
end program
