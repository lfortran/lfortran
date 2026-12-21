module directive_ignore_tkr_01_mod
    use iso_c_binding
    implicit none

    integer, parameter, private :: N_PRIV = 4

    interface
        ! Selective !dir$ ignore_tkr (tk) on bind(C) assumed-shape a(:,:)
        subroutine check_cfi_tk(a, out_elem_len, out_rank, out_sum) &
                bind(C, name="check_cfi_elem_len_and_sum_c")
            import :: c_float, c_int32_t, c_double
            real(c_float), intent(in) :: a(:,:)
            !dir$ ignore_tkr (tk) a
            integer(c_int32_t), intent(out) :: out_elem_len, out_rank
            real(c_double), intent(out) :: out_sum
        end subroutine check_cfi_tk

        ! Selective !dir$ ignore_tkr (dk) on real vs integer for generic disambiguation
        real(c_double) function sum_real_dk(buf, n) bind(C, name="sum_f64_tkr_c")
            import :: c_double, c_float, c_int32_t
            real(c_float), intent(in) :: buf(*)
            !dir$ ignore_tkr (dk) buf
            integer(c_int32_t), value :: n
        end function sum_real_dk

        integer(c_int32_t) function sum_int_dk(buf, n) bind(C, name="sum_i32_tkr_c")
            import :: c_int32_t, c_int64_t
            integer(c_int64_t), intent(in) :: buf(*)
            !dir$ ignore_tkr (dk) buf
            integer(c_int32_t), value :: n
        end function sum_int_dk

        ! Default !DIR$ IGNORE_TKR var (applies tkrd)
        real(c_double) function sum_default_dir(buf, n) bind(C, name="sum_f64_tkr_c")
            import :: c_double, c_float, c_int32_t
            real(c_float), intent(in) :: buf(*)
            !DIR$ IGNORE_TKR buf
            integer(c_int32_t), value :: n
        end function sum_default_dir

        ! !DEC$ IGNORE_TKR with & continuation
        real(c_double) function sum_dec_tkr(buf, n) bind(C, name="sum_f64_tkr_c")
            import :: c_double, c_float, c_int32_t
            real(c_float), intent(in) :: buf(*)
            !DEC$ IGNORE_TKR &
            !DEC$   (tkd) buf
            integer(c_int32_t), value :: n
        end function sum_dec_tkr

        ! !DEC$ ATTRIBUTES NO_ARG_CHECK with & continuation
        real(c_double) function sum_dec_nac(buf, n) bind(C, name="sum_f64_tkr_c")
            import :: c_double, c_float, c_int32_t
            real(c_float), intent(in) :: buf(*)
            !DEC$ ATTRIBUTES &
            !DEC$   NO_ARG_CHECK :: buf
            integer(c_int32_t), value :: n
        end function sum_dec_nac

        ! BindC character array & scalar dummies with !dir$ ignore_tkr (tkr)
        integer(c_int32_t) function bindc_char_arr(buf, n) bind(C, name="sum_bytes_c")
            import :: c_char, c_int32_t
            character(kind=c_char), intent(in) :: buf(*)
            !dir$ ignore_tkr (tkr) buf
            integer(c_int32_t), value :: n
        end function bindc_char_arr

        integer(c_int32_t) function bindc_char_scalar(buf, n) bind(C, name="sum_bytes_c")
            import :: c_char, c_int32_t
            character(kind=c_char), intent(in) :: buf
            !dir$ ignore_tkr (tkr) buf
            integer(c_int32_t), value :: n
        end function bindc_char_scalar

        subroutine fill_f64_out_arr(buf, n, base) bind(C, name="fill_f64_tkr_c")
            import :: c_float, c_int32_t, c_double
            real(c_float), intent(out) :: buf(*)
            !dir$ ignore_tkr (tkr) buf
            integer(c_int32_t), value :: n
            real(c_double), value :: base
        end subroutine fill_f64_out_arr

        subroutine fill_f64_out_scalar(buf, n, base) bind(C, name="fill_f64_tkr_c")
            import :: c_float, c_int32_t, c_double
            real(c_float), intent(out) :: buf
            !dir$ ignore_tkr (tkr) buf
            integer(c_int32_t), value :: n
            real(c_double), value :: base
        end subroutine fill_f64_out_scalar

        ! BindC optional assumed-shape with !dir$ ignore_tkr (tk)
        integer(c_int32_t) function check_cfi_opt_tk(a, out_elem_len, out_sum) &
                bind(C, name="check_cfi_opt_tk_c")
            import :: c_float, c_int32_t, c_double
            real(c_float), intent(in), optional :: a(:,:)
            !dir$ ignore_tkr (tk) a
            integer(c_int32_t), intent(out) :: out_elem_len
            real(c_double), intent(out) :: out_sum
        end function check_cfi_opt_tk

        ! BindC optional non-descriptor dummy with !dir$ ignore_tkr (tkr)
        integer(c_int32_t) function opt_check_tkr(buf) bind(C, name="opt_check_tkr_c")
            import :: c_float, c_int32_t
            real(c_float), intent(in), optional :: buf
            !dir$ ignore_tkr (tkr) buf
        end function opt_check_tkr

        ! Explicit-shape dummy with a private module parameter bound
        real(c_double) function sum_priv_bound(buf, n) bind(C, name="sum_f64_tkr_c")
            import :: c_double, c_int32_t, c_float, N_PRIV
            real(c_float), intent(in) :: buf(N_PRIV)
            !dir$ ignore_tkr (tkr) buf
            integer(c_int32_t), value :: n
        end function sum_priv_bound
    end interface

    ! Generic interface disambiguating real vs integer overloads with !dir$ ignore_tkr (dk)
    interface gen_sum_dk
        procedure sum_real_dk
        procedure sum_int_dk
    end interface gen_sum_dk

contains

    ! Bare !dir$ ignore_tkr (applies to all dummies)
    subroutine bare_copy(src, dst)
        integer(c_int32_t), intent(in) :: src(*)
        integer(c_int32_t), intent(out) :: dst(*)
        !dir$ ignore_tkr
        dst(1) = src(1)
    end subroutine bare_copy

    ! Fortran Source assumed-shape a(:,:) with !dir$ ignore_tkr (tk)
    subroutine source_assumed_shape_tk(a, n1, n2)
        real(c_float), intent(in) :: a(:,:)
        !dir$ ignore_tkr (tk) a
        integer, intent(out) :: n1, n2
        n1 = size(a, 1)
        n2 = size(a, 2)
    end subroutine source_assumed_shape_tk

    ! !dir$ ignore_tkr (c) suppressing contiguous copy-in on strided section
    logical function check_no_copy_in(a, orig_ptr)
        real(c_double), contiguous, target, intent(in) :: a(:)
        !dir$ ignore_tkr (c) a
        type(c_ptr), intent(in) :: orig_ptr
        check_no_copy_in = c_associated(c_loc(a(1)), orig_ptr)
    end function check_no_copy_in

    ! Source character array & scalar dummies with !dir$ ignore_tkr (tkr)
    integer(c_int32_t) function source_char_arr(buf, n)
        character(len=1), intent(in) :: buf(*)
        !dir$ ignore_tkr (tkr) buf
        integer(c_int32_t), intent(in) :: n
        source_char_arr = bindc_char_arr(buf, n)
    end function source_char_arr

    integer(c_int32_t) function source_char_scalar(buf, n)
        character(len=*), intent(in) :: buf
        !dir$ ignore_tkr (tkr) buf
        integer(c_int32_t), intent(in) :: n
        source_char_scalar = bindc_char_scalar(buf, n)
    end function source_char_scalar

    ! OpenMP continued directive followed by !GCC$/!DIR$ must not swallow directive
    subroutine omp_followed_by_dir(buf, n, out_sum)
        real(c_float), intent(in) :: buf(*)
        !$omp threadprivate &
        !DIR$ ignore_tkr (tkr) buf
        integer(c_int32_t), intent(in) :: n
        real(c_double), intent(out) :: out_sum
        out_sum = sum_default_dir(buf, n)
    end subroutine omp_followed_by_dir

    ! Forwarding bind(C) optional assumed-shape dummy to bind(C) optional non-descriptor ignore_tkr dummy
    integer(c_int32_t) function forward_bindc_opt_arr_to_scalar(a) bind(C)
        real(c_double), intent(in), optional :: a(:,:)
        forward_bindc_opt_arr_to_scalar = opt_check_tkr(a)
    end function forward_bindc_opt_arr_to_scalar

end module directive_ignore_tkr_01_mod

program directive_ignore_tkr_01
    use iso_c_binding
    use directive_ignore_tkr_01_mod
    implicit none

    real(c_double), target :: d2(2, 3), d4(4), x(6)
    real(c_double), allocatable :: da(:,:)
    integer(c_int32_t) :: i32(3), elem_len, rnk, is_pres
    integer(c_int8_t) :: b4(4)
    real(c_double) :: s_out
    real(c_float) :: f_src(2), f_dst(2)
    integer :: n1, n2
    character(len=4) :: cstr
    character(len=1) :: carr(4)
    integer(c_int32_t) :: i4_val

    ! 1. BindC assumed-shape with !dir$ ignore_tkr (tk) -> CFI elem_len == 8, rank == 2
    d2 = reshape([1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0], [2, 3])
    call check_cfi_tk(d2, elem_len, rnk, s_out)
    if (elem_len /= 8 .or. rnk /= 2 .or. abs(s_out - 21.0d0) > 1.0d-12) error stop 1

    ! 2. Source assumed-shape with !dir$ ignore_tkr (tk)
    call source_assumed_shape_tk(d2, n1, n2)
    if (n1 /= 2 .or. n2 /= 3) error stop 2

    ! 3. Generic interface disambiguating real vs integer with !dir$ ignore_tkr (dk)
    if (abs(gen_sum_dk(d2, 6_c_int32_t) - 21.0d0) > 1.0d-12) error stop 3
    i32 = [10_c_int32_t, 20_c_int32_t, 30_c_int32_t]
    if (gen_sum_dk(i32, 3_c_int32_t) /= 60_c_int32_t) error stop 4

    ! 4. Bare !dir$ ignore_tkr
    f_src = [5.5, 6.5]
    f_dst = 0.0
    call bare_copy(f_src, f_dst)
    if (abs(f_dst(1) - 5.5) > 1.0e-5) error stop 5

    ! 5. Default !DIR$ IGNORE_TKR, !DEC$ IGNORE_TKR (&), !DEC$ ATTRIBUTES NO_ARG_CHECK (&)
    if (abs(sum_default_dir(d2, 6_c_int32_t) - 21.0d0) > 1.0d-12) error stop 6
    if (abs(sum_dec_tkr(d2, 6_c_int32_t) - 21.0d0) > 1.0d-12) error stop 7
    if (abs(sum_dec_nac(d2, 6_c_int32_t) - 21.0d0) > 1.0d-12) error stop 8

    ! 6. !dir$ ignore_tkr (c) suppresses contiguous copy-in
    x = [1.0d0, 2.0d0, 3.0d0, 4.0d0, 5.0d0, 6.0d0]
    if (.not. check_no_copy_in(x(1:6:2), c_loc(x(1)))) error stop 9

    ! 7. Character array & scalar dummies with !dir$ ignore_tkr (tkr) passed BOTH
    !    character AND non-character (integer(1) / integer(4)) in Source & BindC
    cstr = "ABCD"
    carr = ['A', 'B', 'C', 'D']
    b4 = [65_c_int8_t, 66_c_int8_t, 67_c_int8_t, 68_c_int8_t]
    i4_val = 65_c_int32_t + 66_c_int32_t * 256_c_int32_t + &
             67_c_int32_t * 65536_c_int32_t + 68_c_int32_t * 16777216_c_int32_t

    if (bindc_char_arr(carr, 4_c_int32_t) /= 65+66+67+68) error stop 10
    if (bindc_char_arr(b4, 4_c_int32_t) /= 65+66+67+68) error stop 11
    if (bindc_char_arr(i4_val, 4_c_int32_t) /= 65+66+67+68) error stop 12
    if (bindc_char_scalar(cstr, 4_c_int32_t) /= 65+66+67+68) error stop 13
    if (bindc_char_scalar(b4, 4_c_int32_t) /= 65+66+67+68) error stop 14
    if (bindc_char_scalar(i4_val, 4_c_int32_t) /= 65+66+67+68) error stop 15

    if (source_char_arr(carr, 4_c_int32_t) /= 65+66+67+68) error stop 16
    if (source_char_arr(b4, 4_c_int32_t) /= 65+66+67+68) error stop 17
    if (source_char_arr(i4_val, 4_c_int32_t) /= 65+66+67+68) error stop 18
    if (source_char_scalar(cstr, 4_c_int32_t) /= 65+66+67+68) error stop 19
    if (source_char_scalar(b4, 4_c_int32_t) /= 65+66+67+68) error stop 20
    if (source_char_scalar(i4_val, 4_c_int32_t) /= 65+66+67+68) error stop 21

    ! 8. OpenMP continued line followed by !DIR$ ignore_tkr
    call omp_followed_by_dir(d2, 6_c_int32_t, s_out)
    if (abs(s_out - 21.0d0) > 1.0d-12) error stop 22

    ! 9. Strided array section with intent(out) passed to array and scalar ignore_tkr dummies
    x = 0.0d0
    call fill_f64_out_arr(x(1:6:2), 3_c_int32_t, 100.0d0)
    if (abs(x(1) - 101.0d0) > 1.0d-12) error stop 23
    if (abs(x(3) - 102.0d0) > 1.0d-12) error stop 23
    if (abs(x(5) - 103.0d0) > 1.0d-12) error stop 23
    call fill_f64_out_scalar(x(2:6:2), 3_c_int32_t, 50.0d0)
    if (abs(x(2) - 51.0d0) > 1.0d-12) error stop 24
    if (abs(x(4) - 52.0d0) > 1.0d-12) error stop 24
    if (abs(x(6) - 53.0d0) > 1.0d-12) error stop 24

    ! 10. Unallocated & allocated allocatable passed to bind(C) optional assumed-shape ignore_tkr(tk)
    is_pres = check_cfi_opt_tk(da, elem_len, s_out)
    if (is_pres /= 0 .or. elem_len /= -1) error stop 25
    allocate(da(2, 2))
    da = reshape([10.0d0, 20.0d0, 30.0d0, 40.0d0], [2, 2])
    is_pres = check_cfi_opt_tk(da, elem_len, s_out)
    if (is_pres /= 1 .or. elem_len /= 8 .or. abs(s_out - 100.0d0) > 1.0d-12) error stop 26
    deallocate(da)
    is_pres = check_cfi_opt_tk(da, elem_len, s_out)
    if (is_pres /= 0 .or. elem_len /= -1) error stop 27

    ! 11. Forwarding absent & present bind(C) optional assumed-shape dummy to optional non-descriptor ignore_tkr dummy
    if (forward_bindc_opt_arr_to_scalar() /= 0) error stop 28
    if (forward_bindc_opt_arr_to_scalar(d2) /= 1) error stop 29

    ! 12. Explicit-shape dummy with private module parameter bound
    d4 = [2.0d0, 4.0d0, 6.0d0, 8.0d0]
    if (abs(sum_priv_bound(d4, 4_c_int32_t) - 20.0d0) > 1.0d-12) error stop 30

    print *, "ok"
end program directive_ignore_tkr_01
