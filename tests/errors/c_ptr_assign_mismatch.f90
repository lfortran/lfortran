program c_ptr_assign_mismatch
    use iso_c_binding, only: c_ptr, c_funptr, c_null_funptr
    implicit none
    type :: t
        type(c_ptr) :: ptr
    end type
    type(t) :: v
    type(c_ptr) :: ptr
    integer :: x

    ptr = 1
    x = ptr
    ptr = c_null_funptr
    associate (p => v%ptr)
        p = 1
    end associate
end program
