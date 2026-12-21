module directive_no_arg_check_01_mod
  use, intrinsic :: iso_c_binding
  implicit none

  interface
    ! Directives BEFORE dummy declarations (TorchFort style)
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

    ! Directive AFTER dummy declarations, mixed case
    subroutine tf_inplace_add(buf, n, dtype) bind(C, name="tf_inplace_add_c")
      import
      real(c_float) :: buf(*)
      integer(c_int), value :: n, dtype
      !gcc$ ATTRIBUTES NO_ARG_CHECK :: buf
    end subroutine tf_inplace_add

    function tf_check_chars(buf, n) result(res) bind(C, name="tf_check_chars_c")
      import
      !GCC$ attributes no_arg_check :: buf
      real(c_float) :: buf(*)
      integer(c_int), value :: n
      integer(c_int) :: res
    end function tf_check_chars

    ! Non-bind(C) interfaces (Open MPI style): array dummy and scalar dummy
    subroutine ompi_buf_add_one(buf, n, dtype)
      import
      !GCC$ attributes no_arg_check :: buf
      real(c_float) :: buf(*)
      integer(c_int), intent(in) :: n, dtype
    end subroutine ompi_buf_add_one

    subroutine ompi_scalar_buf_read(buf, n, dtype, out_sum)
      import
      !GCC$ attributes no_arg_check :: buf
      integer(c_int) :: buf
      integer(c_int), intent(in) :: n, dtype
      integer(c_int64_t), intent(out) :: out_sum
    end subroutine ompi_scalar_buf_read
  end interface

contains

  subroutine test_assumed_shape(a)
    real(c_double), intent(inout) :: a(:,:)
    integer(c_int64_t) :: s
    ! Unrecognized directives in executable/spec parts must be ignored as comments
    !dir$ ivdep
    call ompi_buf_add_one(a, int(size(a), c_int), 2_c_int)
    call ompi_scalar_buf_read(a, int(size(a), c_int), 2_c_int, s)
    ! Expected entries: 10+1.25, 20+1.25, 30+1.25, 40+1.25 -> trunc sum = 104
    if (s /= 104_c_int64_t) error stop 20
  end subroutine test_assumed_shape

end module directive_no_arg_check_01_mod

program directive_no_arg_check_01
  use, intrinsic :: iso_c_binding
  use directive_no_arg_check_01_mod
  implicit none

  ! real(4): 1D and 2D
  real(c_float) :: f1_in(4), f1_out(4), f_loss
  real(c_float) :: f2_in(2, 3), f2_out(2, 3)

  ! real(8): 1D, 2D, 3D, 4D + scalar writeback + allocatable + strided slice
  real(c_double) :: d1_in(4), d1_out(4), d_loss
  real(c_double) :: d2_in(2, 3), d2_out(2, 3)
  real(c_double) :: d3_in(2, 2, 2), d3_out(2, 2, 2)
  real(c_double) :: d4_in(2, 2, 2, 2), d4_out(2, 2, 2, 2)
  real(c_double), allocatable :: d_alloc(:,:)
  real(c_double) :: d_strided(6)

  ! integer(4) 2D and integer(8) 3D + scalar
  integer(c_int32_t) :: i32_in(2, 2), i32_out(2, 2), i32_loss
  integer(c_int64_t) :: i64_in(2, 2, 2), i64_out(2, 2, 2), i64_loss, i64_scalar, s64

  ! character scalar
  character(len=4) :: cstr
  integer(c_int) :: res, i

  ! 1. real(c_float) 1D
  f1_in = [1.0_c_float, 2.0_c_float, 3.0_c_float, 4.0_c_float]
  f_loss = -1.0_c_float
  res = tf_scale_and_sum(f1_in, f1_out, f_loss, 4_c_size_t, 1_c_int)
  if (res /= 10_c_int) error stop 1
  if (any(abs(f1_out - [3.0_c_float, 5.0_c_float, 7.0_c_float, 9.0_c_float]) > 1.0e-5_c_float)) error stop 2
  if (abs(f_loss - 24.0_c_float) > 1.0e-5_c_float) error stop 3

  ! 2. real(c_float) 2D
  f2_in = reshape([1.0_c_float, 2.0_c_float, 3.0_c_float, 4.0_c_float, 5.0_c_float, 6.0_c_float], [2, 3])
  res = tf_scale_and_sum(f2_in, f2_out, f_loss, 6_c_size_t, 1_c_int)
  if (res /= 10_c_int) error stop 4
  if (abs(f_loss - 48.0_c_float) > 1.0e-5_c_float) error stop 5

  ! 3. real(c_double) 1D with real(c_double) scalar loss_val writeback
  d1_in = [1.0_c_double, 2.0_c_double, 3.0_c_double, 4.0_c_double]
  d_loss = -1.0_c_double
  res = tf_scale_and_sum(d1_in, d1_out, d_loss, 4_c_size_t, 2_c_int)
  if (res /= 20_c_int) error stop 6
  if (any(abs(d1_out - [3.5_c_double, 6.5_c_double, 9.5_c_double, 12.5_c_double]) > 1.0e-12_c_double)) error stop 7
  if (abs(d_loss - 32.0_c_double) > 1.0e-12_c_double) error stop 8

  ! 4. real(c_double) 2D, 3D, 4D
  d2_in = 2.0_c_double
  res = tf_scale_and_sum(d2_in, d2_out, d_loss, 6_c_size_t, 2_c_int)
  if (res /= 20_c_int .or. abs(d_loss - 39.0_c_double) > 1.0e-12_c_double) error stop 9

  d3_in = 1.0_c_double
  res = tf_scale_and_sum(d3_in, d3_out, d_loss, 8_c_size_t, 2_c_int)
  if (res /= 20_c_int .or. abs(d_loss - 28.0_c_double) > 1.0e-12_c_double) error stop 10

  d4_in = 0.5_c_double
  res = tf_scale_and_sum(d4_in, d4_out, d_loss, 16_c_size_t, 2_c_int)
  if (res /= 20_c_int .or. abs(d_loss - 32.0_c_double) > 1.0e-12_c_double) error stop 11

  ! 5. integer(c_int32_t) 2D
  i32_in = reshape([1_c_int32_t, 2_c_int32_t, 3_c_int32_t, 4_c_int32_t], [2, 2])
  res = tf_scale_and_sum(i32_in, i32_out, i32_loss, 4_c_size_t, 3_c_int)
  if (res /= 30_c_int .or. i32_loss /= 48_c_int32_t) error stop 12

  ! 6. integer(c_int64_t) 3D
  i64_in = 2_c_int64_t
  res = tf_scale_and_sum(i64_in, i64_out, i64_loss, 8_c_size_t, 4_c_int)
  if (res /= 40_c_int .or. i64_loss /= 104_c_int64_t) error stop 13

  ! 7. Non-contiguous array section copy-in / copy-out with real(8)
  d_strided = [1.0_c_double, 2.0_c_double, 3.0_c_double, 4.0_c_double, 5.0_c_double, 6.0_c_double]
  call tf_inplace_add(d_strided(1:6:2), 3_c_int, 2_c_int)
  if (abs(d_strided(1) - 101.0_c_double) > 1.0e-12_c_double) error stop 14
  if (abs(d_strided(2) - 2.0_c_double) > 1.0e-12_c_double) error stop 15
  if (abs(d_strided(3) - 103.0_c_double) > 1.0e-12_c_double) error stop 16
  if (abs(d_strided(5) - 105.0_c_double) > 1.0e-12_c_double) error stop 17

  ! 8. Scalar passed to array dummy (both bind(C) and non-bind(C))
  i64_scalar = 42_c_int64_t
  call tf_inplace_add(i64_scalar, 1_c_int, 4_c_int)
  if (i64_scalar /= 1042_c_int64_t) error stop 18
  call ompi_buf_add_one(i64_scalar, 1_c_int, 4_c_int)
  if (i64_scalar /= 1049_c_int64_t) error stop 19

  ! 9. Allocatable/assumed-shape descriptor array passed to non-bind(C) array & scalar dummies
  allocate(d_alloc(2, 2))
  d_alloc = reshape([10.0_c_double, 20.0_c_double, 30.0_c_double, 40.0_c_double], [2, 2])
  call test_assumed_shape(d_alloc)
  if (abs(d_alloc(1, 1) - 11.25_c_double) > 1.0e-12_c_double) error stop 21
  if (abs(d_alloc(2, 2) - 41.25_c_double) > 1.0e-12_c_double) error stop 22

  ! 10. Character scalar passed to array and scalar no_arg_check dummies
  cstr = "ABCD"
  res = tf_check_chars(cstr, 4_c_int)
  if (res /= 65 + 66 + 67 + 68) error stop 23
  call ompi_scalar_buf_read(cstr, 4_c_int, 5_c_int, s64)
  if (s64 /= int(65 + 66 + 67 + 68, c_int64_t)) error stop 24

  ! Unrecognized !GCC$ / !DIR$ hints in executable code are ignored as comments
  !GCC$ unroll 4
  !dir$ vector always
  do i = 1, 2
    if (i < 1) error stop 25
  end do

  print *, "PASS"
end program directive_no_arg_check_01
