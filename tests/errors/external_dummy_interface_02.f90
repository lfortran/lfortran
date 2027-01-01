! With --implicit-interface, an interface body for a name that EXTERNAL declares is
! accepted for an untyped dummy procedure only
subroutine external_interface(exi_f)
    integer, external :: exi_f
    interface
        integer function exi_f(k)  ! {Error} Function already defined
            integer, intent(in) :: k
        end function
    end interface
    print *, exi_f(1)
end subroutine external_interface

subroutine external_interface_no_dummy()
    external :: exi_s
    interface
        subroutine exi_s(k)  ! {Error} Subroutine already defined
            integer, intent(in) :: k
        end subroutine
    end interface
    call exi_s(1)
end subroutine external_interface_no_dummy
