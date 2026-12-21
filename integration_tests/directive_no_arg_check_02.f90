program directive_no_arg_check_02
  use, intrinsic :: iso_c_binding
  use directive_no_arg_check_02_mod
  implicit none

  real(c_double) :: d_in(2, 2), d_out(2, 2), d_loss
  character(len=4) :: carr(2)
  integer(c_int) :: res
  integer(c_int64_t) :: s64

  ! 1. Generic interface resolution + separate-file .mod roundtrip
  d_in = reshape([1.0_c_double, 2.0_c_double, 3.0_c_double, 4.0_c_double], [2, 2])
  res = generic_scale_and_sum(d_in, d_out, d_loss, 4_c_size_t, 2_c_int)
  if (res /= 20_c_int .or. abs(d_loss - 32.0_c_double) > 1.0e-12_c_double) error stop 1

  ! 2. Character array passed to scalar no_arg_check dummy
  carr(1) = "ABCD"
  carr(2) = "EFGH"
  call ompi_scalar_buf_read(carr, 8_c_int, 5_c_int, s64)
  if (s64 /= int(65 + 66 + 67 + 68 + 69 + 70 + 71 + 72, c_int64_t)) error stop 2

  ! 3. CChar value actual passed to scalar no_arg_check dummy
  call test_cchar_value('Z', s64)
  if (s64 /= 90_c_int64_t) error stop 3

  ! 4. Non-bind(C) module procedure with no_arg_check whose unmangled name
  ! collides with a bind(C) declaration in the same module
  call colliding_fn(d_in, 4_c_int, s64)
  if (s64 /= 10_c_int64_t) error stop 4

  print *, "PASS"
end program directive_no_arg_check_02
