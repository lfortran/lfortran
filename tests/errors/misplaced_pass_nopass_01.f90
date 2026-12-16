! PASS and NOPASS are allowed only on procedure pointer components
! of a derived type (F2018 C757/C760).
module misplaced_pass_nopass_01
    implicit none

    type :: t
        integer :: val = 0
        ! Invalid: non-procedure-pointer components
        integer, pass :: a
        integer, nopass :: b
        integer, pass(x) :: c
        ! Valid: procedure pointer components
        procedure(sub_pass), pointer, pass :: p1 => null()
        procedure(sub_pass2), pointer, pass(self) :: p2 => null()
        procedure(sub_nopass), pointer, nopass :: p3 => null()
    end type

    abstract interface
        subroutine sub_pass(this)
            import :: t
            class(t), intent(in) :: this
        end subroutine
        subroutine sub_pass2(n, self)
            import :: t
            integer, intent(in) :: n
            class(t), intent(in) :: self
        end subroutine
        subroutine sub_nopass(n)
            integer, intent(in) :: n
        end subroutine
    end interface

contains

    subroutine s()
        ! Invalid: local data variables
        integer, pass :: x
        integer, nopass :: y
        integer, pass(x) :: z
        ! Invalid: procedure pointers outside a derived type
        procedure(sub_nopass), pointer, pass :: p
        procedure(sub_nopass), pointer, nopass :: q
        procedure(sub_nopass), pointer, pass(x) :: r
    end subroutine

end module misplaced_pass_nopass_01
