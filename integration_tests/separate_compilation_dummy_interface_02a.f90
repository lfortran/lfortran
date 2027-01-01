module separate_compilation_dummy_interface_02_types
    implicit none
    type :: point
        integer :: a = 0
    end type
end module

module separate_compilation_dummy_interface_02_calls
    implicit none
contains
    ! The type is only named in the procedure's own USE and in the interface
    ! body of its optional dummy procedure.
    subroutine call_function(i, f)
        use separate_compilation_dummy_interface_02_types, only: point
        integer, intent(out) :: i
        interface
            function f(n) result(x)
                import point
                integer, intent(in) :: n
                type(point) :: x
            end function
        end interface
        optional :: f
        type(point) :: l
        l%a = 4
        if (present(f)) l = f(7)
        i = l%a
    end subroutine

    subroutine call_subroutine(i, f)
        use separate_compilation_dummy_interface_02_types, only: point
        integer, intent(out) :: i
        interface
            subroutine f(x)
                import
                type(point), intent(inout) :: x
            end subroutine
        end interface
        optional :: f
        type(point) :: l
        l%a = 4
        if (present(f)) call f(l)
        i = l%a
    end subroutine
end module
