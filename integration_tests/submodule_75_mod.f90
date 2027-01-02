module submodule_75_mod
    implicit none
    integer :: mod_n = 3

    type :: base_t
        integer :: n = 3
    end type base_t

    type, extends(base_t) :: child_t
    end type child_t

    interface
        module subroutine scale_by_member(me, x, y)
            class(child_t), intent(inout) :: me
            real, dimension(me%n), intent(in) :: x
            real, dimension(me%n), intent(out) :: y
        end subroutine scale_by_member

        module subroutine scale_by_mod_var(x, y)
            real, dimension(mod_n), intent(in) :: x
            real, dimension(mod_n), intent(out) :: y
        end subroutine scale_by_mod_var
    end interface
end module submodule_75_mod
