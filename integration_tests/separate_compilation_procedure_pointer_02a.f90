! Module declaring public implicit-interface procedure pointers initialized to
! private module procedures, for separate compilation testing.
module separate_compilation_procedure_pointer_02a_mod
  implicit none
  private

  procedure(), pointer, public :: psub => my_sub
  procedure(integer), pointer, public :: pfn => my_fn

  type, public :: holder_t
    procedure(), pointer, nopass :: p => my_sub
  end type holder_t

  public :: my_sub2, step_saved
contains
  subroutine my_sub(a, n)
    integer, intent(in) :: n
    real(8), intent(inout) :: a(n)
    a = a + 1.0d0
  end subroutine my_sub

  subroutine my_sub2(a, n)
    integer, intent(in) :: n
    real(8), intent(inout) :: a(n)
    a = a * 2.0d0
  end subroutine my_sub2

  integer function my_fn(k)
    integer, intent(in) :: k
    my_fn = k + 7
  end function my_fn

  subroutine step_saved(a, n)
    integer, intent(in) :: n
    real(8), intent(inout) :: a(n)
    procedure(), pointer :: p => my_sub
    call p(a, n)
    p => my_sub2
  end subroutine step_saved
end module separate_compilation_procedure_pointer_02a_mod
