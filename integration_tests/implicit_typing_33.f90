! A DATA statement of a module uses the implicit typing rules of that module,
! not the default rules or those of an earlier program unit.
module implicit_typing_33_none
  implicit none
  real :: w
contains
  subroutine call_set(x)
    real, intent(in) :: x
    call set(x)
  end subroutine
  subroutine set(x)
    real, intent(in) :: x
    w = abs(x)
  end subroutine
end module

module implicit_typing_33_real8
  implicit real(8) (a-h, o-z)
  integer :: n(4)
  character(2) :: names(3)
  data (n(i), i = 1, 4) /1, 2, 3, 4/
  data (names(k), k = 1, 3) /'H ', 'He', 'Li'/
end module

module implicit_typing_33_integer
  implicit integer (a-z)
  integer :: m(4), t(2, 3)
  real :: r(3)
  data (m(x), x = 1, 4) /1, 2, 3, 4/
  data ((t(p, q), p = 1, 2), q = 1, 3) /1, 2, 3, 4, 5, 6/
  data (r(k), k = 1, 3) /1.0, 2.0, 3.0/
  interface
    module subroutine total(s)
      integer, intent(out) :: s
    end subroutine
  end interface
contains
  integer function sum_m()
    sum_m = 0
    do x = 1, 4
      sum_m = sum_m + m(x)
    end do
  end function
end module

submodule (implicit_typing_33_integer) implicit_typing_33_sub
  implicit integer (a-z)
  integer :: u(3)
  data (u(y), y = 1, 3) /10, 20, 30/
contains
  module subroutine total(s)
    integer, intent(out) :: s
    s = 0
    do y = 1, 3
      s = s + u(y)
    end do
  end subroutine
end submodule

program implicit_typing_33
  use implicit_typing_33_none, only: call_set, w
  use implicit_typing_33_real8, only: n, names
  use implicit_typing_33_integer, only: m, t, r, sum_m, total
  implicit none
  integer :: s
  call call_set(-2.5)
  if (w /= 2.5) error stop 1
  if (any(n /= [1, 2, 3, 4])) error stop 2
  if (names(1) /= 'H' .or. names(2) /= 'He' .or. names(3) /= 'Li') error stop 3
  if (sum_m() /= 10 .or. m(3) /= 3) error stop 4
  if (t(2, 1) /= 2 .or. t(1, 3) /= 5) error stop 5
  if (any(abs(r - [1.0, 2.0, 3.0]) > 1e-6)) error stop 6
  call total(s)
  if (s /= 60) error stop 7
end program
