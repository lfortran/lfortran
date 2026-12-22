module c_ptr_param_array_01_m1
    use iso_c_binding, only: c_ptr, c_null_ptr, c_funptr, c_null_funptr, c_associated
    implicit none
    type(c_ptr), parameter :: ptrs(2) = [c_null_ptr, c_null_ptr]
    type(c_ptr), parameter :: shifted_ptrs(0:1) = [c_null_ptr, c_null_ptr]
    type(c_funptr), parameter :: fptrs(2) = [c_null_funptr, c_null_funptr]

    type :: holder_t
        type(c_ptr) :: p = c_null_ptr
        type(c_funptr) :: fp = c_null_funptr
    end type holder_t

    type(holder_t), parameter :: holders(2) = [holder_t(), holder_t()]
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
end module c_ptr_param_array_01_m1
