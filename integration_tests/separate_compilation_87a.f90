! Compiled with --separate-compilation, the module file of this module
! omits the procedure bodies: a unit that uses it does not know which
! components `use_it` reads.
module separate_compilation_87a
    implicit none
    type :: t
        real :: a(4)
    end type
contains
    subroutine use_it(x, s)
        type(t), intent(in) :: x
        real, intent(out) :: s
        s = sum(x%a)
    end subroutine
end module
