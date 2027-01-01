subroutine f_mpi_ext(x, out_val)
    use iso_c_binding
    implicit none
    integer(c_int32_t), intent(in) :: x
    integer, intent(out) :: out_val
    out_val = x + 41
end subroutine f_mpi_ext

program directive_no_arg_check_02
    use iso_c_binding
    use directive_no_arg_check_02_mod
    implicit none

    real(c_double) :: d1(3), d_val, res
    real(c_double), allocatable :: da(:,:)
    character(len=2) :: ca(2)
    character(len=3), allocatable :: ca_opt(:)
    class(*), allocatable :: poly
    class(*), allocatable :: u_arr(:)
    type(non_bindc_str_box) :: box
    integer :: out_val

    ! 1. Separate-file .mod roundtrip & generic interface wrapping no_arg_check
    d1 = [1.0d0, 2.0d0, 3.0d0]
    if (abs(mod_sum_f64(d1, 3_c_int32_t) - 6.0d0) > 1.0d-12) error stop 1
    if (abs(gen_sum_buf(d1, 3_c_int32_t) - 6.0d0) > 1.0d-12) error stop 2

    ! 2. Open MPI #15331 O1 pattern: call g_mpi(1, out_val)
    call g_mpi(1, out_val)
    if (out_val /= 42) error stop 3

    ! 3. Character array to scalar no_arg_check dummy
    ca(1) = "AB"
    ca(2) = "CD"
    if (mod_check_chars_scalar(ca, 4_c_int32_t) /= 65+66+67+68) error stop 4

    ! 4. CChar VALUE actual to scalar no_arg_check dummy
    if (check_cchar_value('Z') /= 90) error stop 5

    ! 5. Non-bind(C) OPTIONAL dummy with no_arg_check: omitted, unallocated, allocated
    if (non_bindc_opt_sum(n=4_c_int32_t) /= -1) error stop 6
    if (non_bindc_opt_sum(da, 4_c_int32_t) /= -1) error stop 7
    allocate(da(2, 2))
    da = reshape([10.0d0, 20.0d0, 30.0d0, 40.0d0], [2, 2])
    if (non_bindc_opt_sum(da, 4_c_int32_t) /= 100) error stop 8

    ! 6. bind(C) OPTIONAL dummy with no_arg_check: omitted, unallocated, allocated, forwarded
    if (mod_opt_check_c() /= 0) error stop 9
    deallocate(da)
    if (mod_opt_check_c(da) /= 0) error stop 10
    allocate(da(2, 2))
    da = 77.0d0
    if (mod_opt_check_c(da) /= 77) error stop 11
    if (forward_opt_to_bindc() /= 0) error stop 12
    d_val = 55.0d0
    if (forward_opt_to_bindc(d_val) /= 55) error stop 13

    ! 7. type(*) array and scalar forwarded to no_arg_check
    if (abs(forward_type_star_arr(d1, 3_c_int32_t) - 6.0d0) > 1.0d-12) error stop 14
    if (abs(forward_type_star_scalar(d_val) - 55.0d0) > 1.0d-12) error stop 15

    ! 8. class(*), allocatable scalar actual passed to no_arg_check
    allocate(poly, source=88.5d0)
    if (abs(mod_sum_f64(poly, 1_c_int32_t) - 88.5d0) > 1.0d-12) error stop 16
    deallocate(poly)

    ! 9. Non-bind(C) struct with character(len=4) component (flat copy-in + copy-out)
    box%tag = 10_c_int32_t
    box%label = "ABCD"
    if (mod_check_flat_str_struct(box) /= 10 + 65 + 66 + 67 + 68) error stop 17
    call mod_modify_flat_str_struct(box)
    if (box%tag /= 15 .or. box%label /= "BCDE") error stop 18

    ! 10. ENTRY statement dummy arguments with no_arg_check
    call entry_host(d1, 3_c_int32_t, res)
    if (abs(res - 6.0d0) > 1.0d-12) error stop 19
    call entry_alt(d1, 3_c_int32_t, res)
    if (abs(res - 12.0d0) > 1.0d-12) error stop 20

    ! 11. BindC vs Source unmangled name collision (`sum_f64_c` module sub vs C `sum_f64_c`)
    if (abs(collide_name_c(d1, 3_c_int32_t) - 6.0d0) > 1.0d-12) error stop 21
    call sum_f64_c(d_val, res)
    if (abs(res - 155.0d0) > 1.0d-12) error stop 22

    ! 12. Procedure combining type(*) + no_arg_check with assumed-shape dummy
    if (abs(mix_type_star_and_assumed_shape(d1, d1) - 12.0d0) > 1.0d-12) error stop 23

    ! 13. class(*) array section passed to no_arg_check (verifying element 2 payload)
    allocate(u_arr, source=[11.0d0, 22.0d0, 33.0d0])
    if (abs(mod_sum_f64(u_arr(2:3), 2_c_int32_t) - 55.0d0) > 1.0d-12) error stop 24
    deallocate(u_arr)

    ! 14. Unallocated character allocatable array passed to bind(C) optional no_arg_check dummy
    if (mod_opt_check_c(ca_opt) /= 0) error stop 25

    print *, "ok"
end program directive_no_arg_check_02
