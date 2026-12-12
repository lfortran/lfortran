! A defined assignment `d = d` by a procedure of a generic interface whose
! first dummy argument is intent(out) is `call set(d, (d))` (F2023
! 15.4.3.4.3): the value is not lost when the first dummy argument becomes
! undefined and is default-initialized on entry (#18956).
module defined_assignment_10_m
  implicit none
  type :: t
    integer :: i = 2
  end type

  interface assignment(=)
    module procedure set
  end interface
contains
  subroutine set(a, b)
    type(t), intent(out) :: a
    type(t), intent(in) :: b
    a%i = b%i
  end subroutine
end module

program defined_assignment_10
  use defined_assignment_10_m
  implicit none
  type(t) :: d, e(2)
  d%i = 4
  d = d
  if (d%i /= 4) error stop 1
  e(1)%i = 7
  e(2) = e(1)
  e(1) = e(1)
  if (e(1)%i /= 7) error stop 2
  if (e(2)%i /= 7) error stop 3
  print *, "ok"
end program
