module c_ptr_param_array_01_m1
    use iso_c_binding, only: c_ptr, c_null_ptr, c_funptr, c_null_funptr, c_associated
    implicit none
    type(c_ptr), parameter :: ptrs(2) = [c_null_ptr, c_null_ptr]
    type(c_ptr), parameter :: ptrs3(3) = [c_null_ptr, c_null_ptr, c_null_ptr]
    type(c_ptr), parameter :: shifted_ptrs(0:1) = [c_null_ptr, c_null_ptr]
    type(c_funptr), parameter :: fptrs(2) = [c_null_funptr, c_null_funptr]

    type :: holder_t
        type(c_ptr) :: p = c_null_ptr
        type(c_funptr) :: fp = c_null_funptr
        type(c_ptr) :: pa(2) = [c_null_ptr, c_null_ptr]
    end type holder_t

    type(holder_t), parameter :: holders(2) = [holder_t(), holder_t()]

    type :: node_t
        integer :: v = 1
    end type node_t

    type :: node_holder_t
        type(node_t), pointer :: p => null()
    end type node_holder_t

    type(node_holder_t) :: h_var
    type(node_holder_t), parameter :: node_holders(2) = &
        [node_holder_t(null(h_var%p)), node_holder_t(null(h_var%p))]
contains
    subroutine check_cptr_val(q)
        type(c_ptr), value :: q
        if (c_associated(q)) error stop 101
    end subroutine check_cptr_val

    subroutine check_cptr_arr(arr)
        type(c_ptr), intent(in) :: arr(:)
        if (size(arr) /= 2) error stop 102
        if (c_associated(arr(1))) error stop 103
        if (c_associated(arr(2))) error stop 104
    end subroutine check_cptr_arr

    subroutine check_m1_sections()
        type(c_ptr) :: s1(2) = ptrs3(1:2)
        type(c_ptr) :: s2(2) = ptrs3(3:1:-2)
        if (c_associated(s1(1)) .or. c_associated(s1(2))) error stop 105
        if (c_associated(s2(1)) .or. c_associated(s2(2))) error stop 106
        call check_cptr_arr(ptrs3(1:2))
        call check_cptr_arr(ptrs3(3:1:-2))
    end subroutine check_m1_sections
end module c_ptr_param_array_01_m1
