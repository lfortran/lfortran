! An elemental defined assignment `b = b(2)` on a class(t) dummy array is
! `call copy(b, (b(2)))` (F2023 15.4.3.4.3): every element receives the
! value of b(2) from before the assignment (#16545). Not labelled gfortran:
! GFortran 16.2 has an internal compiler error on `b = b(2)`.
module defined_assignment_11_m
  implicit none
  type :: t
    integer :: k = 0
  end type

  interface assignment(=)
    module procedure copy
  end interface
contains
  elemental subroutine copy(to, from)
    class(t), intent(inout) :: to
    class(t), intent(in) :: from
    to%k = from%k + 10
  end subroutine

  subroutine work(b)
    class(t), intent(inout) :: b(:)
    b = b(2)
  end subroutine
end module

program defined_assignment_11
  use defined_assignment_11_m
  implicit none
  type(t) :: y(4)
  y%k = [1, 2, 3, 4]
  call work(y)
  print *, y%k
  if (any(y%k /= [12, 12, 12, 12])) error stop
end program
