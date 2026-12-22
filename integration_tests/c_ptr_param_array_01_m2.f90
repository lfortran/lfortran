module c_ptr_param_array_01_m2
    use c_ptr_param_array_01_m1, only: ptrs, shifted_ptrs, fptrs, holders, &
        check_cptr_val, check_cptr_arr
    use iso_c_binding, only: c_ptr, c_funptr, c_associated
    implicit none
    type(c_ptr) :: mod_p = ptrs(1)
    type(c_ptr) :: mod_pa(2) = ptrs
    type(c_funptr) :: mod_fp = fptrs(1)
contains
    subroutine check_with_assumed_shape(arr)
        integer, intent(in) :: arr(:)
        if (size(arr) /= 3) error stop 201
        if (c_associated(ptrs(1))) error stop 202
        if (c_associated(fptrs(2))) error stop 203
        if (c_associated(holders(1)%p)) error stop 204
        if (c_associated(holders(2)%fp)) error stop 205
    end subroutine check_with_assumed_shape

    subroutine check_array_ops(i)
        integer, intent(in) :: i
        type(c_ptr) :: loc_p = ptrs(1)
        type(c_ptr) :: loc_pa(2) = ptrs
        type(c_ptr) :: p, a(2), b(2, 1)
        type(c_funptr) :: fp
        integer :: s(size([ptrs(1), ptrs(2)]))

        if (size(s) /= 2) error stop 210
        if (c_associated(mod_p)) error stop 211
        if (c_associated(mod_pa(1)) .or. c_associated(mod_pa(2))) error stop 212
        if (c_associated(mod_fp)) error stop 213
        if (c_associated(loc_p)) error stop 214
        if (c_associated(loc_pa(1)) .or. c_associated(loc_pa(2))) error stop 215

        if (c_associated(ptrs(1))) error stop 216
        if (c_associated(ptrs(i))) error stop 217
        if (c_associated(shifted_ptrs(0))) error stop 218
        if (c_associated(shifted_ptrs(i - 1))) error stop 219
        if (c_associated(fptrs(1))) error stop 220
        if (c_associated(fptrs(i))) error stop 221
        if (c_associated(holders(1)%p)) error stop 222
        if (c_associated(holders(i)%p)) error stop 223
        if (c_associated(holders(1)%fp)) error stop 224
        if (c_associated(holders(i)%fp)) error stop 225

        p = ptrs(1)
        if (c_associated(p)) error stop 226
        p = ptrs(i)
        if (c_associated(p)) error stop 227
        fp = fptrs(1)
        if (c_associated(fp)) error stop 228
        fp = fptrs(i)
        if (c_associated(fp)) error stop 229

        a = [ptrs(1), ptrs(2)]
        if (c_associated(a(1)) .or. c_associated(a(2))) error stop 230
        b = reshape(ptrs, [2, 1])
        if (c_associated(b(1, 1)) .or. c_associated(b(2, 1))) error stop 231

        call check_cptr_val(ptrs(1))
        call check_cptr_val(ptrs(i))
        call check_cptr_arr(ptrs)
    end subroutine check_array_ops
end module c_ptr_param_array_01_m2
