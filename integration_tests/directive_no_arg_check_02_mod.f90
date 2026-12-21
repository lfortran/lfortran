module directive_no_arg_check_02_mod
  use, intrinsic :: iso_c_binding
  implicit none

  interface
    function tf_scale_and_sum(input, output, loss_val, n, dtype) result(res) &
        bind(C, name="tf_scale_and_sum")
      import
      !dir$ ignore_tkr (dk)input, (dk)output, (k)loss_val
      !GCC$ attributes no_arg_check :: input, output, loss_val
      real(c_float) :: input(*), output(*)
      real(c_float) :: loss_val
      integer(c_size_t), value :: n
      integer(c_int), value :: dtype
      integer(c_int) :: res
    end function tf_scale_and_sum

    subroutine ompi_scalar_buf_read(buf, n, dtype, out_sum)
      import
      !GCC$ attributes no_arg_check :: buf
      integer(c_int) :: buf
      integer(c_int), intent(in) :: n, dtype
      integer(c_int64_t), intent(out) :: out_sum
    end subroutine ompi_scalar_buf_read

    ! Unmangled name collides with module subroutine `colliding_fn` below
    function colliding_fn_c(n, x) result(res) bind(C, name="colliding_fn")
      import
      integer(c_int), value :: n
      real(c_double), value :: x
      integer(c_int) :: res
    end function colliding_fn_c
  end interface

  ! Generic interface wrapping a no_arg_check procedure
  interface generic_scale_and_sum
    procedure tf_scale_and_sum
  end interface

contains

  subroutine colliding_fn(buf, n, out_sum)
    !GCC$ attributes no_arg_check :: buf
    real(c_float) :: buf(*)
    integer(c_int), intent(in) :: n
    integer(c_int64_t), intent(out) :: out_sum
    call ompi_scalar_buf_read(buf, n, 2_c_int, out_sum)
  end subroutine colliding_fn

  subroutine test_cchar_value(ch, out_sum) bind(C)
    character(kind=c_char), value :: ch
    integer(c_int64_t), intent(out) :: out_sum
    call ompi_scalar_buf_read(ch, 1_c_int, 5_c_int, out_sum)
  end subroutine test_cchar_value

end module directive_no_arg_check_02_mod
