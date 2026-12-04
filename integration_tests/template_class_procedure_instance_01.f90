! A type declared in a main program or in a procedure binds a procedure that
! an instantiation in the same scoping unit creates. Such a procedure is not
! an internal procedure.
module template_class_procedure_instance_01_m
    implicit none
    template tm {t}
        deferred type :: t
    contains
        function ident(x) result(r)
            type(t), intent(in) :: x
            type(t) :: r
            r = x
        end function
    end template
contains
    integer function in_module_procedure(i)
        integer, intent(in) :: i
        instantiate tm {integer}, only: iident => ident
        type :: w
        contains
            procedure, nopass :: iident
            generic :: g => iident
        end type
        type(w) :: x
        in_module_procedure = x%iident(i) + x%g(i)
    end function
end module

program template_class_procedure_instance_01
    use template_class_procedure_instance_01_m
    implicit none
    instantiate tm {integer}, only: iident => ident
    type :: w
    contains
        procedure, nopass :: iident
        generic :: g => iident
    end type
    type(w) :: x
    if (x%iident(5) /= 5) error stop
    if (x%g(6) /= 6) error stop
    if (in_module_procedure(7) /= 14) error stop
    if (in_internal_procedure(8) /= 8) error stop
    print *, x%g(6), in_module_procedure(7), in_internal_procedure(8)
contains
    integer function in_internal_procedure(i)
        integer, intent(in) :: i
        instantiate tm {integer}, only: jident => ident
        type :: v
        contains
            procedure, nopass :: jident
        end type
        type(v) :: y
        in_internal_procedure = y%jident(i)
    end function
end program
