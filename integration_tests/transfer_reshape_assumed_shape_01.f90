module transfer_reshape_assumed_shape_01_mod
   use iso_fortran_env, only: int64
   implicit none
contains
   integer function n_words(a) result(r)
      real, intent(in) :: a(:, :)
      r = size(transfer(reshape(a, [size(a)]), [0]))
   end function

   integer function word_sum(a) result(r)
      real, intent(in) :: a(:, :)
      r = sum(transfer(reshape(a, [size(a)]), [0]))
   end function

   pure logical function same_bits(a, b) result(r)
      real, intent(in) :: a(:, :), b(:, :)
      r = all(transfer(reshape(a, [size(a)]), [0_int64]) == &
              transfer(reshape(b, [size(b)]), [0_int64]))
   end function
end module

program transfer_reshape_assumed_shape_01
   use transfer_reshape_assumed_shape_01_mod
   implicit none
   real :: x(3, 2), y(3, 2)
   x = 0.0
   y = 0.0
   if (n_words(x) /= 6) error stop
   if (word_sum(x) /= 0) error stop
   if (.not. same_bits(x, y)) error stop
   y(2, 2) = 1.0
   if (same_bits(x, y)) error stop
   if (word_sum(y) /= transfer(1.0, 0)) error stop
   if (n_words(x(:2, :)) /= 4) error stop
   print *, "ok"
end program
