module c_ptr_param_array_01_m2
    use c_ptr_param_array_01_m1, only: ptrs, ptrs3, shifted_ptrs, fptrs, &
        holder_t, holders, node_holder_t, node_holders, &
        check_cptr_val, check_cptr_arr, check_m1_sections
    use iso_c_binding, only: c_ptr, c_funptr, c_associated
    implicit none
    type(c_ptr) :: mod_p = ptrs(1)
    type(c_ptr) :: mod_pa(2) = ptrs
    type(c_ptr) :: mod_sec(2) = ptrs3(1:2)
    type(c_ptr) :: mod_stride(2) = ptrs3(3:1:-2)
    type(c_ptr) :: mod_rev(2) = ptrs(2:1:-1)
    type(c_funptr) :: mod_fp = fptrs(1)
    type(holder_t) :: mod_h
contains
    subroutine check_with_assumed_shape(arr)
        integer, intent(in) :: arr(:)
        type(node_holder_t) :: nh
        if (size(arr) /= 3) error stop 201
        if (c_associated(ptrs(1))) error stop 202
        if (c_associated(fptrs(2))) error stop 203
        if (c_associated(holders(1)%p)) error stop 204
        if (c_associated(holders(2)%fp)) error stop 205
        nh = node_holders(1)
        if (associated(nh%p)) error stop 206
        call check_cptr_arr(ptrs3(3:1:-2))
    end subroutine check_with_assumed_shape

    subroutine check_array_ops(i)
        integer, intent(in) :: i
        type(c_ptr) :: loc_p = ptrs(1)
        type(c_ptr) :: loc_pa(2) = ptrs
        type(c_ptr) :: loc_sec(2) = ptrs3(1:2)
        type(c_ptr) :: loc_stride(2) = ptrs3(3:1:-2)
        type(c_ptr) :: loc_rev(2) = ptrs(2:1:-1)
        type(holder_t) :: loc_h
        type(node_holder_t) :: loc_nh
        type(c_ptr) :: p, a(2), b(2, 1)
        type(c_funptr) :: fp
        integer :: s(size([ptrs(1), ptrs(2)]))

        if (size(s) /= 2) error stop 210
        if (c_associated(mod_p)) error stop 211
        if (c_associated(mod_pa(1)) .or. c_associated(mod_pa(2))) error stop 212
        if (c_associated(mod_fp)) error stop 213
        if (c_associated(loc_p)) error stop 214
        if (c_associated(loc_pa(1)) .or. c_associated(loc_pa(2))) error stop 215
        if (c_associated(mod_sec(1)) .or. c_associated(mod_sec(2))) error stop 240
        if (c_associated(mod_stride(1)) .or. c_associated(mod_stride(2))) error stop 241
        if (c_associated(mod_rev(1)) .or. c_associated(mod_rev(2))) error stop 242
        if (c_associated(loc_sec(1)) .or. c_associated(loc_sec(2))) error stop 243
        if (c_associated(loc_stride(1)) .or. c_associated(loc_stride(2))) error stop 244
        if (c_associated(loc_rev(1)) .or. c_associated(loc_rev(2))) error stop 245
        if (c_associated(mod_h%pa(1)) .or. c_associated(mod_h%pa(2))) error stop 246
        if (c_associated(loc_h%pa(1)) .or. c_associated(loc_h%pa(2))) error stop 247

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
        if (c_associated(holders(i)%pa(1)) .or. c_associated(holders(i)%pa(2))) error stop 248

        loc_nh = node_holders(1)
        if (associated(loc_nh%p)) error stop 249
        loc_nh = node_holders(i)
        if (associated(loc_nh%p)) error stop 250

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
        a = ptrs3(1:2)
        if (c_associated(a(1)) .or. c_associated(a(2))) error stop 251
        a = ptrs3(3:1:-2)
        if (c_associated(a(1)) .or. c_associated(a(2))) error stop 252

        call check_cptr_val(ptrs(1))
        call check_cptr_val(ptrs(i))
        call check_cptr_arr(ptrs)
        call check_cptr_arr(ptrs3(1:2))
        call check_cptr_arr(ptrs3(3:1:-2))
        call check_cptr_arr(ptrs(2:1:-1))
        call check_m1_sections()
    end subroutine check_array_ops
end module c_ptr_param_array_01_m2
