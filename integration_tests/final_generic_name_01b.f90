module final_generic_name_01_m
    implicit none
    integer :: finals = 0, array_finals = 0, sub_finals = 0

    type :: t
        integer :: i = 3
    contains
        final :: destroy, destroy_array
    end type

    type, extends(t) :: e
        integer, allocatable :: a(:)
    contains
        final :: clean
    end type

    type :: holder
        type(t) :: c
    end type

    interface destroy
        module procedure destroy, destroy_integer
    end interface
    interface destroy_array
        module procedure destroy_array
    end interface
    interface clean
        module procedure clean
    end interface

    interface
        module subroutine in_submodule()
        end subroutine
    end interface
contains
    impure subroutine destroy(x)
        type(t), intent(inout) :: x
        finals = finals + x%i
    end subroutine

    subroutine destroy_array(x)
        type(t), intent(inout) :: x(:)
        array_finals = array_finals + sum(x%i)
    end subroutine

    subroutine destroy_integer(x)
        integer, intent(inout) :: x
        x = 0
    end subroutine

    subroutine clean(x)
        type(e), intent(inout) :: x
        sub_finals = sub_finals + size(x%a)
    end subroutine

    subroutine local()
        type(t) :: v
        v%i = 4
    end subroutine
end module

submodule (final_generic_name_01_m) final_generic_name_01_s
    implicit none
    type :: ts
        integer :: k = 7
    contains
        final :: finish
    end type
    interface finish
        procedure finish
    end interface
contains
    subroutine finish(x)
        type(ts), intent(inout) :: x
        finals = finals + x%k
    end subroutine

    module subroutine in_submodule()
        type(ts) :: v
        v%k = 9
    end subroutine
end submodule
