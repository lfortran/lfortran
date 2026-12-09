module bindc_runtime_clash_01_m
   use, intrinsic :: iso_c_binding, only: c_int
   implicit none
contains
   integer(c_int) function str_compare(a, b) bind(c, name="str_compare")
      integer(c_int), value :: a, b
      str_compare = a + b
   end function str_compare

   subroutine check_comparisons(s, t, exp_lt, exp_gt, exp_eq, exp_ne, exp_le, exp_ge)
      character(len=*), intent(in) :: s, t
      logical, intent(in) :: exp_lt, exp_gt, exp_eq, exp_ne, exp_le, exp_ge
      if ((s < t) .neqv. exp_lt) error stop 10
      if ((s > t) .neqv. exp_gt) error stop 11
      if ((s == t) .neqv. exp_eq) error stop 12
      if ((s /= t) .neqv. exp_ne) error stop 13
      if ((s <= t) .neqv. exp_le) error stop 14
      if ((s >= t) .neqv. exp_ge) error stop 15
   end subroutine check_comparisons
end module bindc_runtime_clash_01_m

program bindc_runtime_clash_01
   use bindc_runtime_clash_01_m, only: str_compare, check_comparisons
   implicit none

   if (str_compare(40, 2) /= 42) error stop 1
   if (str_compare(-5, 5) /= 0) error stop 2

   call check_comparisons("abc", "abd", .true., .false., .false., .true., .true., .false.)
   call check_comparisons("abd", "abc", .false., .true., .false., .true., .false., .true.)
   call check_comparisons("abc", "abc   ", .false., .false., .true., .false., .true., .true.)
   call check_comparisons("ab", "abc", .true., .false., .false., .true., .true., .false.)
end program bindc_runtime_clash_01
