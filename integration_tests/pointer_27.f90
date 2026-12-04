module pointer_27_types
    implicit none

    type :: t_item
        integer :: val = 0
    end type

    type :: t_diag
        real(8), pointer :: full(:,:,:) => null()
        type(t_item), pointer :: item => null()
    end type

contains

    subroutine sub_callee_real(diagFull, is_assoc)
        real(8), pointer :: diagFull(:,:,:)
        logical, intent(out) :: is_assoc
        is_assoc = associated(diagFull)
    end subroutine

    subroutine sub_callee_item(item_ptr, is_assoc)
        type(t_item), pointer :: item_ptr
        logical, intent(out) :: is_assoc
        is_assoc = associated(item_ptr)
    end subroutine

end module

module pointer_27_caller
    use pointer_27_types
    implicit none
contains

    subroutine sub_a(n, is_assoc)
        integer, intent(in) :: n
        logical, intent(out) :: is_assoc
        real(8), target :: cgs(n, n, n)
        real(8), pointer :: p_cgs(:,:,:)
        cgs = 1.0d0
        p_cgs => cgs(:, :, n:1:-1)
        if (.not. associated(p_cgs)) error stop 1
        p_cgs => null()
        is_assoc = associated(p_cgs)
    end subroutine

    subroutine sub_b(d, is_assoc_real, is_assoc_item)
        type(t_diag), intent(in) :: d
        logical, intent(out) :: is_assoc_real, is_assoc_item
        call sub_callee_real(diagFull = null(d%full), is_assoc = is_assoc_real)
        call sub_callee_item(item_ptr = null(d%item), is_assoc = is_assoc_item)
    end subroutine

    subroutine sub_same_scope(d, is_assoc_real)
        type(t_diag), intent(in) :: d
        logical, intent(out) :: is_assoc_real
        real(8), target :: a(2, 2, 2)
        real(8), pointer :: p(:,:,:)
        a = 2.0d0
        p => a
        p => null()
        if (associated(p)) error stop 2
        call sub_callee_real(diagFull = null(d%full), is_assoc = is_assoc_real)
    end subroutine

end module

program pointer_27
    use pointer_27_types
    use pointer_27_caller
    implicit none

    type(t_diag) :: d
    logical :: is_assoc, is_assoc_real, is_assoc_item

    call sub_a(2, is_assoc)
    if (is_assoc) error stop 3

    call sub_b(d, is_assoc_real, is_assoc_item)
    if (is_assoc_real) error stop 4
    if (is_assoc_item) error stop 5

    call sub_same_scope(d, is_assoc_real)
    if (is_assoc_real) error stop 6
end program
