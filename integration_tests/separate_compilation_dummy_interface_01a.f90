module separate_compilation_dummy_interface_01_types
    implicit none
    integer, parameter :: npoints = 3
    type :: point
        integer :: a = 0
    end type
end module

! Each procedure names the type in a USE of its own, and the interface body of
! its dummy procedure imports it from there. Nothing else in the interface of
! the procedure refers to that name.
module separate_compilation_dummy_interface_01_calls
    implicit none
contains
    subroutine call_function(i, f)
        use separate_compilation_dummy_interface_01_types, only: point
        integer, intent(out) :: i
        interface
            function f(n) result(x)
                import point
                integer, intent(in) :: n
                type(point) :: x
            end function
        end interface
        type(point) :: l
        l = f(7)
        i = l%a
    end subroutine

    subroutine call_subroutine(i, f)
        use separate_compilation_dummy_interface_01_types, only: renamed => point
        integer, intent(out) :: i
        interface
            subroutine f(x)
                import
                type(renamed), intent(inout) :: x
            end subroutine
        end interface
        type(renamed) :: l
        l%a = 4
        call f(l)
        i = l%a
    end subroutine

    subroutine call_array(i, f)
        use separate_compilation_dummy_interface_01_types, only: point, npoints
        integer, intent(out) :: i
        interface
            subroutine f(x)
                import :: point, npoints
                type(point), intent(inout) :: x(npoints)
            end subroutine
        end interface
        type(point) :: l(npoints)
        l%a = 5
        call f(l)
        i = sum(l%a)
    end subroutine

    ! The interface body has a dummy procedure with an interface of its own.
    subroutine call_nested(i, f, g)
        use separate_compilation_dummy_interface_01_types, only: point
        integer, intent(out) :: i
        interface
            subroutine f(k, h)
                import :: point
                integer, intent(out) :: k
                interface
                    subroutine h(x)
                        import :: point
                        type(point), intent(inout) :: x
                    end subroutine
                end interface
            end subroutine
            subroutine g(x)
                import :: point
                type(point), intent(inout) :: x
            end subroutine
        end interface
        call f(i, g)
    end subroutine
end module
