module directive_ignore_tkr_01_mod
  use, intrinsic :: iso_c_binding
  implicit none

  interface
    ! Selective !dir$ ignore_tkr WITHOUT !GCC$ attributes no_arg_check
    function tkr_train(input, output, loss_val, n, dtype) result(res) &
        bind(C, name="tkr_train_c")
      import
      !dir$ ignore_tkr (dk)input, (dk)output, &
      !dir$   (k)loss_val
      real(c_float) :: input(*), output(*)
      real(c_float) :: loss_val
      integer(c_size_t), value :: n
      integer(c_int), value :: dtype
      integer(c_int) :: res
    end function tkr_train

    ! !dir$ ignore_tkr (tkd)
    function tkr_sum_tkd(data_arr, n, dtype) result(res) &
        bind(C, name="tkr_sum_any_c")
      import
      !dir$ ignore_tkr (tkd)data_arr
      real(c_float) :: data_arr(*)
      integer(c_size_t), value :: n
      integer(c_int), value :: dtype
      integer(c_int64_t) :: res
    end function tkr_sum_tkd

    ! !dir$ ignore_tkr without letter list (default T, K, R, D)
    function tkr_sum_default(data_arr, n, dtype) result(res) &
        bind(C, name="tkr_sum_any_c")
      import
      !DIR$ IGNORE_TKR data_arr
      real(c_float) :: data_arr(*)
      integer(c_size_t), value :: n
      integer(c_int), value :: dtype
      integer(c_int64_t) :: res
    end function tkr_sum_default

    ! !DEC$ ignore_tkr alias
    function tkr_sum_dec(data_arr, n, dtype) result(res) &
        bind(C, name="tkr_sum_any_c")
      import
      !DEC$ IGNORE_TKR (tkr) data_arr
      real(c_float) :: data_arr(*)
      integer(c_size_t), value :: n
      integer(c_int), value :: dtype
      integer(c_int64_t) :: res
    end function tkr_sum_dec

    ! !DEC$ attributes no_arg_check alias with free-form line continuation
    function tkr_sum_dec_nac(data_arr, n, dtype) result(res) &
        bind(C, name="tkr_sum_any_c")
      import
      !DEC$ ATTRIBUTES &
      !DEC$   NO_ARG_CHECK :: data_arr
      real(c_float) :: data_arr(*)
      integer(c_size_t), value :: n
      integer(c_int), value :: dtype
      integer(c_int64_t) :: res
    end function tkr_sum_dec_nac
  end interface

contains

  subroutine char_array_dummy_tkr(buf, expected)
    !dir$ ignore_tkr (tkr) buf
    character(len=4) :: buf(*)
    character(len=4), intent(in) :: expected
    if (buf(1) /= expected) error stop 31
  end subroutine char_array_dummy_tkr

end module directive_ignore_tkr_01_mod

program directive_ignore_tkr_01
  use, intrinsic :: iso_c_binding
  use directive_ignore_tkr_01_mod
  implicit none

  real(c_float) :: f2_in(2, 2), f2_out(2, 2), f_loss
  real(c_double) :: d3_in(2, 2, 2), d3_out(2, 2, 2), d_loss
  integer(c_int32_t) :: i32_2d(2, 3)
  integer(c_int64_t) :: i64_3d(2, 2, 2)
  character(len=4) :: carr(2), cstr
  integer(c_int) :: res
  integer(c_int64_t) :: s

  f2_in = 1.0_c_float
  res = tkr_train(f2_in, f2_out, f_loss, 4_c_size_t, 1_c_int)
  if (res /= 1_c_int .or. abs(f_loss - 8.0_c_float) > 1.0e-5_c_float) error stop 1

  d3_in = 3.0_c_double
  res = tkr_train(d3_in, d3_out, d_loss, 8_c_size_t, 2_c_int)
  if (res /= 2_c_int .or. abs(d_loss - 40.0_c_double) > 1.0e-12_c_double) error stop 2

  i32_2d = reshape([1_c_int32_t, 2_c_int32_t, 3_c_int32_t, 4_c_int32_t, 5_c_int32_t, 6_c_int32_t], [2, 3])
  s = tkr_sum_tkd(i32_2d, 6_c_size_t, 3_c_int)
  if (s /= 21_c_int64_t) error stop 3

  i64_3d = 5_c_int64_t
  s = tkr_sum_default(i64_3d, 8_c_size_t, 4_c_int)
  if (s /= 40_c_int64_t) error stop 4

  s = tkr_sum_dec(d3_in, 8_c_size_t, 2_c_int)
  if (s /= 24_c_int64_t) error stop 5

  s = tkr_sum_dec_nac(i32_2d, 6_c_size_t, 3_c_int)
  if (s /= 21_c_int64_t) error stop 6

  ! Character array and scalar passed to character array dummy with ignore_tkr(tkr)
  carr(1) = "ABCD"
  carr(2) = "EFGH"
  call char_array_dummy_tkr(carr, "ABCD")
  cstr = "WXYZ"
  call char_array_dummy_tkr(cstr, "WXYZ")

  print *, "PASS"
end program directive_ignore_tkr_01
