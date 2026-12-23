module directive_no_arg_check_02_mod
    use iso_c_binding
    implicit none

    type :: non_bindc_str_box
        integer(c_int32_t) :: tag
        character(len=4) :: label
    end type non_bindc_str_box

    interface
        real(c_double) function mod_sum_f64(buf, n) bind(C, name="sum_f64_c")
            import :: c_double, c_int32_t, c_float
            real(c_float), intent(in) :: buf(*)
            !GCC$ attributes no_arg_check :: buf
            integer(c_int32_t), value :: n
        end function mod_sum_f64

        integer(c_int32_t) function mod_check_chars_scalar(buf, n) bind(C, name="check_chars_c")
            import :: c_int32_t, c_float
            real(c_float), intent(in) :: buf
            !GCC$ attributes no_arg_check :: buf
            integer(c_int32_t), value :: n
        end function mod_check_chars_scalar

        integer(c_int32_t) function mod_opt_check_c(buf) bind(C, name="opt_check_c")
            import :: c_int32_t, c_float
            real(c_float), intent(in), optional :: buf
            !GCC$ attributes no_arg_check :: buf
        end function mod_opt_check_c

        integer(c_int32_t) function mod_check_flat_str_struct(buf) bind(C, name="check_flat_str_struct_c")
            import :: c_int32_t, c_float
            real(c_float), intent(in) :: buf
            !GCC$ attributes no_arg_check :: buf
        end function mod_check_flat_str_struct

        subroutine mod_modify_flat_str_struct(buf) bind(C, name="modify_flat_str_struct_c")
            import :: c_float
            real(c_float), intent(inout) :: buf
            !GCC$ attributes no_arg_check :: buf
        end subroutine mod_modify_flat_str_struct

        ! BindC interface with same unmangled name as a Source subroutine below
        real(c_double) function collide_name_c(buf, n) bind(C, name="sum_f64_c")
            import :: c_double, c_int32_t, c_float
            real(c_float), intent(in) :: buf(*)
            !GCC$ attributes no_arg_check :: buf
            integer(c_int32_t), value :: n
        end function collide_name_c
    end interface

    ! Generic interface wrapping no_arg_check
    interface gen_sum_buf
        module procedure mod_sum_wrapper
    end interface gen_sum_buf

    ! Open MPI #15331 O1 pattern
    interface g_mpi
        subroutine f_mpi_ext(x, out_val)
            type(*), dimension(*), intent(in) :: x
            !GCC$ ATTRIBUTES NO_ARG_CHECK :: x
            integer, intent(out) :: out_val
        end subroutine f_mpi_ext
    end interface g_mpi

contains

    real(c_double) function mod_sum_wrapper(buf, n)
        real(c_float), intent(in) :: buf(*)
        !GCC$ attributes no_arg_check :: buf
        integer(c_int32_t), intent(in) :: n
        mod_sum_wrapper = mod_sum_f64(buf, n)
    end function mod_sum_wrapper

    ! Non-bind(C) OPTIONAL dummy with no_arg_check
    integer(c_int32_t) function non_bindc_opt_sum(buf, n)
        real(c_float), intent(in), optional :: buf(*)
        !GCC$ attributes no_arg_check :: buf
        integer(c_int32_t), intent(in) :: n
        if (present(buf)) then
            non_bindc_opt_sum = int(mod_sum_f64(buf, n), c_int32_t)
        else
            non_bindc_opt_sum = -1_c_int32_t
        end if
    end function non_bindc_opt_sum

    ! Forwarding optional dummy to bind(C) optional dummy with no_arg_check
    integer(c_int32_t) function forward_opt_to_bindc(buf)
        real(c_double), intent(in), optional :: buf
        forward_opt_to_bindc = mod_opt_check_c(buf)
    end function forward_opt_to_bindc

    ! Forwarding type(*) array and scalar to no_arg_check
    real(c_double) function forward_type_star_arr(x, n)
        type(*), intent(in) :: x(*)
        integer(c_int32_t), intent(in) :: n
        forward_type_star_arr = mod_sum_f64(x, n)
    end function forward_type_star_arr

    real(c_double) function forward_type_star_scalar(x)
        type(*), intent(in) :: x
        forward_type_star_scalar = mod_sum_f64(x, 1_c_int32_t)
    end function forward_type_star_scalar

    ! Forwarding CChar VALUE actual to scalar no_arg_check dummy
    integer(c_int32_t) function check_cchar_value(ch)
        character(kind=c_char), value :: ch
        check_cchar_value = mod_check_chars_scalar(ch, 1_c_int32_t)
    end function check_cchar_value

    ! ENTRY statement dummy with no_arg_check
    subroutine entry_host(a, n, res)
        real(c_float), intent(in) :: a(*), b(*)
        !GCC$ attributes no_arg_check :: a, b
        integer(c_int32_t), intent(in) :: n
        real(c_double), intent(out) :: res
        res = mod_sum_f64(a, n)
        return
    entry entry_alt(b, n, res)
        res = mod_sum_f64(b, n) * 2.0d0
    end subroutine entry_host

    ! Source procedure whose unmangled name is `sum_f64_c` (colliding with C symbol
    ! `sum_f64_c` declared in the bind(C) interface above!)
    subroutine sum_f64_c(x, out_val)
        real(c_float), intent(in) :: x
        !GCC$ attributes no_arg_check :: x
        real(c_double), intent(out) :: out_val
        out_val = mod_sum_f64(x, 1_c_int32_t) + 100.0d0
    end subroutine sum_f64_c

    ! Procedure combining type(*) + no_arg_check with an assumed-shape dummy
    real(c_double) function mix_type_star_and_assumed_shape(x, y)
        type(*), intent(in) :: x(*)
        !GCC$ attributes no_arg_check :: x
        real(c_double), intent(in) :: y(:)
        mix_type_star_and_assumed_shape = mod_sum_f64(x, int(size(y), c_int32_t)) + sum(y)
    end function mix_type_star_and_assumed_shape

end module directive_no_arg_check_02_mod
