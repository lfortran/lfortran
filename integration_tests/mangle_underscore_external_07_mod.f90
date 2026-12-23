module mangle_underscore_external_07_mod
    implicit none
    interface
        subroutine mue07_add(x, y)
            integer, intent(in) :: x
            integer, intent(out) :: y
        end subroutine
    end interface
end module
