module kwargs_03_mod
    implicit none

    type :: node_t
        integer :: val = 0
    contains
        procedure :: check_method
    end type

contains

    subroutine sub_arr_ptr(a, ptr)
        integer, intent(in) :: a
        real(8), pointer :: ptr(:,:,:)
        if (a /= 1) error stop
        if (associated(ptr)) error stop
    end subroutine

    subroutine sub_opt_ptr(q, expect_present, expect_assoc)
        integer, pointer, intent(in), optional :: q
        logical, intent(in) :: expect_present, expect_assoc
        if (present(q) .neqv. expect_present) error stop
        if (present(q)) then
            if (associated(q) .neqv. expect_assoc) error stop
        end if
    end subroutine

    subroutine sub_derived_ptr(p)
        type(node_t), pointer, intent(in) :: p
        if (associated(p)) error stop
    end subroutine

    integer function func_opt_int(i)
        integer, intent(in), optional :: i
        if (present(i)) then
            func_opt_int = i
        else
            func_opt_int = -99
        end if
    end function

    logical function func_ptr(p)
        integer, pointer, intent(in) :: p
        func_ptr = associated(p)
    end function

    subroutine check_method(this, a, ptr)
        class(node_t), intent(in) :: this
        integer, intent(in) :: a
        real(8), pointer :: ptr(:)
        if (this%val /= 7) error stop
        if (a /= 2) error stop
        if (associated(ptr)) error stop
    end subroutine

end module

program kwargs_03
    use kwargs_03_mod
    implicit none
    integer, target :: tgt = 5
    integer, pointer :: ip => null()
    type(node_t) :: obj

    ! Non-optional 3D pointer array dummy via keyword
    call sub_arr_ptr(a = 1, ptr = null())
    call sub_arr_ptr(ptr = null(), a = 1)

    ! Optional pointer dummy: null() is present and disassociated
    call sub_opt_ptr(q = null(), expect_present = .true., expect_assoc = .false.)
    call sub_opt_ptr(expect_present = .false., expect_assoc = .false.)
    ip => tgt
    call sub_opt_ptr(q = ip, expect_present = .true., expect_assoc = .true.)

    ! Derived-type pointer dummy via keyword
    call sub_derived_ptr(p = null())

    ! Non-pointer non-allocatable optional dummy: null() means absent (F2018 15.5.2.13)
    if (func_opt_int(i = null()) /= -99) error stop
    if (func_opt_int(i = 42) /= 42) error stop

    ! Function with pointer dummy via keyword
    if (func_ptr(p = null())) error stop

    ! Type-bound subroutine with pointer dummy via keyword
    obj%val = 7
    call obj%check_method(a = 2, ptr = null())
    call obj%check_method(ptr = null(), a = 2)

    print *, "ok"
end program
