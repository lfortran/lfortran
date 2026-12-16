module bindc_runtime_clash_03_m
   use, intrinsic :: iso_c_binding, only: c_int
   implicit none
contains
   integer(c_int) function lf_sqrtq(a) bind(c, name="lf_sqrtq")
      integer(c_int), value :: a
      lf_sqrtq = a + 1_c_int
   end function lf_sqrtq

   integer(c_int) function lf_expq(a) bind(c, name="lf_expq")
      integer(c_int), value :: a
      lf_expq = a + 2_c_int
   end function lf_expq

   integer(c_int) function lf_powq(a) bind(c, name="lf_powq")
      integer(c_int), value :: a
      lf_powq = a + 3_c_int
   end function lf_powq

   integer(c_int) function lf_sinq(a) bind(c, name="lf_sinq")
      integer(c_int), value :: a
      lf_sinq = a + 4_c_int
   end function lf_sinq

   integer(c_int) function lf_cosq(a) bind(c, name="lf_cosq")
      integer(c_int), value :: a
      lf_cosq = a + 5_c_int
   end function lf_cosq

   integer(c_int) function lf_logq(a) bind(c, name="lf_logq")
      integer(c_int), value :: a
      lf_logq = a + 6_c_int
   end function lf_logq

   integer(c_int) function lf_f128_sqrt(a) bind(c, name="lf_f128_sqrt")
      integer(c_int), value :: a
      lf_f128_sqrt = a + 7_c_int
   end function lf_f128_sqrt

   integer(c_int) function lf_f128_to_double(a) bind(c, name="lf_f128_to_double")
      integer(c_int), value :: a
      lf_f128_to_double = a + 8_c_int
   end function lf_f128_to_double

   integer(c_int) function format_float128_fortran(a) bind(c, name="format_float128_fortran")
      integer(c_int), value :: a
      format_float128_fortran = a + 9_c_int
   end function format_float128_fortran

   subroutine check_real16_ops(x, y)
      real(16), intent(in) :: x, y
      real(16) :: r, tol
      character(len=80) :: buf

      tol = 1.0e-30_16

      r = sqrt(x)
      if (abs(r - 2.0_16) > tol) error stop 20

      r = exp(y)
      if (abs(r - 1.0_16) > tol) error stop 21

      r = sin(y)
      if (abs(r) > tol) error stop 22

      r = cos(y)
      if (abs(r - 1.0_16) > tol) error stop 23

      r = log(exp(x))
      if (abs(r - x) > tol) error stop 24

      r = x ** 3.0_16
      if (abs(r - 64.0_16) > tol) error stop 25

      write(buf, *) x
      if (len_trim(buf) == 0) error stop 26
      read(buf, *) r
      if (abs(r - x) > tol) error stop 27
   end subroutine check_real16_ops
end module bindc_runtime_clash_03_m

program bindc_runtime_clash_03
   use bindc_runtime_clash_03_m
   implicit none
   real(16) :: x, y

   if (lf_sqrtq(10_c_int) /= 11_c_int) error stop 1
   if (lf_expq(10_c_int) /= 12_c_int) error stop 2
   if (lf_powq(10_c_int) /= 13_c_int) error stop 3
   if (lf_sinq(10_c_int) /= 14_c_int) error stop 4
   if (lf_cosq(10_c_int) /= 15_c_int) error stop 5
   if (lf_logq(10_c_int) /= 16_c_int) error stop 6
   if (lf_f128_sqrt(10_c_int) /= 17_c_int) error stop 7
   if (lf_f128_to_double(10_c_int) /= 18_c_int) error stop 8
   if (format_float128_fortran(10_c_int) /= 19_c_int) error stop 9

   x = 4.0_16
   y = 0.0_16
   call check_real16_ops(x, y)
end program bindc_runtime_clash_03
